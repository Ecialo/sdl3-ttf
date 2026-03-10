{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

{- |
Example     : sdl3-ttf GPU Text
Description : Renders "Hello from sdl3-ttf" using SDL3 GPU API and SDL3_ttf
-}
module Main where

import Control.Monad (unless, when)
import Data.Bits ((.&.), (.|.))
import Data.Word (Word32)
import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr, plusPtr)
import Foreign.Storable (Storable (..), pokeByteOff)
import SDL3
import qualified SDL3.Font as Font
import SDL3.Font.GPU
import SDL3.Font.Text
import System.Exit (exitFailure, exitSuccess)

-- ---------------------------------------------------------------------------
-- Constants
-- ---------------------------------------------------------------------------

winW, winH :: Int
winW = 800
winH = 600

maxVerts, maxIdxs :: Int
maxVerts = 4000
maxIdxs = 6000

-- ---------------------------------------------------------------------------
-- Vertex layout: float3 pos + float4 color + float2 uv = 36 bytes
-- Matches the HLSL vertex shader (shader.vert.hlsl)
-- ---------------------------------------------------------------------------

data Vertex = Vertex
  { vx, vy, vz :: !CFloat
  , vr, vg, vb, va :: !CFloat
  , vu, vv :: !CFloat
  }

instance Storable Vertex where
  sizeOf _ = 36
  alignment _ = 4
  peek p =
    Vertex
      <$> peekByteOff p 0
      <*> peekByteOff p 4
      <*> peekByteOff p 8
      <*> peekByteOff p 12
      <*> peekByteOff p 16
      <*> peekByteOff p 20
      <*> peekByteOff p 24
      <*> peekByteOff p 28
      <*> peekByteOff p 32
  poke p Vertex{..} = do
    pokeByteOff p 0 vx
    pokeByteOff p 4 vy
    pokeByteOff p 8 vz
    pokeByteOff p 12 vr
    pokeByteOff p 16 vg
    pokeByteOff p 20 vb
    pokeByteOff p 24 va
    pokeByteOff p 28 vu
    pokeByteOff p 32 vv

-- ---------------------------------------------------------------------------
-- GPU context passed around the app
-- ---------------------------------------------------------------------------

data AppCtx = AppCtx
  { ctxDevice :: SDLGPUDevice
  , ctxWindow :: SDLWindow
  , ctxPipeline :: SDLGPUGraphicsPipeline
  , ctxVertBuf :: SDLGPUBuffer
  , ctxIdxBuf :: SDLGPUBuffer
  , ctxTransferBuf :: SDLGPUTransferBuffer
  , ctxSampler :: SDLGPUSampler
  , ctxTextEngine :: TextEngine
  , ctxText :: Text
  }

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

die :: String -> IO a
die msg = sdlLog msg >> exitFailure

-- Load a GPU shader by trying MSL (macOS) then SPIR-V.
-- Shaders live in assets/shaders/<base>.{msl,spv}.
loadShader ::
  SDLGPUDevice ->
  FilePath -> -- base path without extension, e.g. "assets/shaders/shader.vert"
  SDLGPUShaderStage ->
  Word32 -> -- numSamplers
  Word32 -> -- numUniformBuffers
  IO SDLGPUShader
loadShader device base stage numSamplers numUniforms = do
  formats <- sdlGetGPUShaderFormats device
  let candidates =
        [ (SDL_GPU_SHADERFORMAT_MSL, base ++ ".msl", "main0")
        , (SDL_GPU_SHADERFORMAT_SPIRV, base ++ ".spv", "main")
        ]
  go candidates formats
 where
  go [] _ = die $ "No supported shader format found for: " ++ base
  go ((fmt, path, ep) : rest) formats
    | formats .&. fmt /= SDL_GPU_SHADERFORMAT_INVALID = do
        mdata <- sdlLoadFile path
        case mdata of
          Nothing -> go rest formats
          Just (ptr, sz) -> do
            let ci =
                  SDLGPUShaderCreateInfo
                    { shaderCode = castPtr ptr
                    , shaderCodeSize = sz
                    , shaderEntryPoint = ep
                    , shaderFormat = fmt
                    , shaderStage = stage
                    , shaderNumSamplers = numSamplers
                    , shaderNumStorageTextures = 0
                    , shaderNumStorageBuffers = 0
                    , shaderNumUniformBuffers = numUniforms
                    , shaderProps = 0
                    }
            msh <- sdlCreateGPUShader device ci
            free ptr
            case msh of
              Just sh -> return sh
              Nothing -> do
                sdlGetError >>= sdlLog . ("Shader create failed: " ++)
                go rest formats
    | otherwise = go rest formats

-- Two 4×4 row-major float matrices packed for the vertex uniform slot.
newtype TwoMat4 = TwoMat4 [Float]

instance Storable TwoMat4 where
  sizeOf _ = 128 -- 2 × 16 × 4 bytes
  alignment _ = 4
  peek p =
    TwoMat4
      <$> mapM
        ( \i -> do
            CFloat f <- peekByteOff p (i * 4)
            return f
        )
        [0 .. 31 :: Int]
  poke p (TwoMat4 fs) =
    mapM_ (\(i, f) -> pokeByteOff p (i * 4) (CFloat f)) (zip [0 ..] fs)

-- Push 2×4×4 row-major float matrices as vertex uniform slot 0.
-- The shader expects: matrix[0] = proj_view, matrix[1] = model.
pushMatrices :: SDLGPUCommandBuffer -> [Float] -> [Float] -> IO ()
pushMatrices cmdbuf proj model =
  sdlPushGPUVertexUniformData cmdbuf 0 (TwoMat4 (proj ++ model))

-- 2D orthographic projection for SDL_ttf GPU vertices.
-- SDL_ttf negates vertex Y (xy[1] = -screen_y), so Y increases upward.
-- This matrix maps pixel x [0..w] → NDC [-1..1] and vertex-y [0..-h] → NDC [1..-1].
ortho2D :: Float -> Float -> [Float]
ortho2D w h =
  [ 2 / w
  , 0
  , 0
  , 0
  , 0
  , 2 / h
  , 0
  , 0
  , 0
  , 0
  , 1
  , 0
  , -1
  , 1
  , 0
  , 1
  ]

identity4 :: [Float]
identity4 =
  [ 1
  , 0
  , 0
  , 0
  , 0
  , 1
  , 0
  , 0
  , 0
  , 0
  , 1
  , 0
  , 0
  , 0
  , 0
  , 1
  ]

-- Default pipeline states (no depth/stencil, no multi-sample)
defaultRasterizer :: SDLGPURasterizerState
defaultRasterizer =
  SDLGPURasterizerState
    { fillMode = SDL_GPU_FILLMODE_FILL
    , cullMode = SDL_GPU_CULLMODE_NONE
    , frontFace = SDL_GPU_FRONTFACE_COUNTER_CLOCKWISE
    , depthBiasConstantFactor = 0
    , depthBiasClamp = 0
    , depthBiasSlopeFactor = 0
    , enableDepthBias = False
    , enableDepthClip = False
    }

defaultMultisample :: SDLGPUMultisampleState
defaultMultisample =
  SDLGPUMultisampleState
    { sampleCount = SDL_GPU_SAMPLECOUNT_1
    , sampleMask = 0
    , enableMask = False
    , enableAlphaToCoverage = False
    }

defaultStencilOp :: SDLGPUStencilOpState
defaultStencilOp =
  SDLGPUStencilOpState
    { stencilFailOp = SDL_GPU_STENCILOP_KEEP
    , stencilPassOp = SDL_GPU_STENCILOP_KEEP
    , stencilDepthFailOp = SDL_GPU_STENCILOP_KEEP
    , stencilCompareOp = SDL_GPU_COMPAREOP_NEVER
    }

defaultDepthStencil :: SDLGPUDepthStencilState
defaultDepthStencil =
  SDLGPUDepthStencilState
    { depthStencilCompareOp = SDL_GPU_COMPAREOP_NEVER
    , backStencilState = defaultStencilOp
    , frontStencilState = defaultStencilOp
    , stencilCompareMask = 0
    , stencilWriteMask = 0
    , enableDepthTest = False
    , enableDepthWrite = False
    , enableStencilTest = False
    }

-- ---------------------------------------------------------------------------
-- Initialisation
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  ok <- sdlInit [SDL_INIT_VIDEO, SDL_INIT_EVENTS]
  unless ok $ die "SDL_Init failed"

  Font.initialize

  mwin <- sdlCreateWindow "Hello from sdl3-ttf" winW winH []
  win <- maybe (die "sdlCreateWindow failed") return mwin

  mdev <-
    sdlCreateGPUDevice
      (SDL_GPU_SHADERFORMAT_MSL .|. SDL_GPU_SHADERFORMAT_SPIRV)
      True
      Nothing
  dev <- maybe (die "sdlCreateGPUDevice failed") return mdev

  ok2 <- sdlClaimWindowForGPUDevice dev win
  unless ok2 $ die "sdlClaimWindowForGPUDevice failed"

  swapFmt <- sdlGetGPUSwapchainTextureFormat dev win

  -- Build pipeline
  pipeline <- buildPipeline dev swapFmt

  -- Vertex buffer
  let vbInfo =
        SDLGPUBufferCreateInfo
          { bufferUsage = SDL_GPU_BUFFERUSAGE_VERTEX
          , bufferSize = fromIntegral (maxVerts * 36)
          , bufferProps = 0
          }
  mvb <- sdlCreateGPUBuffer dev vbInfo
  vb <- maybe (die "vertex buffer alloc failed") return mvb

  -- Index buffer
  let ibInfo =
        SDLGPUBufferCreateInfo
          { bufferUsage = SDL_GPU_BUFFERUSAGE_INDEX
          , bufferSize = fromIntegral (maxIdxs * 4)
          , bufferProps = 0
          }
  mib <- sdlCreateGPUBuffer dev ibInfo
  ib <- maybe (die "index buffer alloc failed") return mib

  -- Transfer buffer (vertices + indices together)
  let tbInfo =
        SDLGPUTransferBufferCreateInfo
          { transferUsage = SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD
          , transferSize = fromIntegral (maxVerts * 36 + maxIdxs * 4)
          , transferProps = 0
          }
  mtb <- sdlCreateGPUTransferBuffer dev tbInfo
  tb <- maybe (die "transfer buffer alloc failed") return mtb

  -- Sampler
  let sampInfo =
        SDLGPUSamplerCreateInfo
          { samplerMinFilter = SDL_GPU_FILTER_LINEAR
          , samplerMagFilter = SDL_GPU_FILTER_LINEAR
          , samplerMipmapMode = SDL_GPU_SAMPLERMIPMAPMODE_LINEAR
          , samplerAddressModeU = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
          , samplerAddressModeV = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
          , samplerAddressModeW = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE
          , samplerMipLodBias = 0
          , samplerMaxAnisotropy = 0
          , samplerCompareOp = SDL_GPU_COMPAREOP_NEVER
          , samplerMinLod = 0
          , samplerMaxLod = 1000
          , samplerEnableAnisotropy = False
          , samplerEnableCompare = False
          , samplerProps = 0
          }
  msamp <- sdlCreateGPUSampler dev sampInfo
  samp <- maybe (die "sampler alloc failed") return msamp

  -- TTF text engine + font + text object
  engine <- createGPUTextEngine (let SDLGPUDevice p = dev in p)
  font <- Font.load "assets/Organ.ttf" 48
  txt <- createText engine font "Hello from sdl3-ttf"

  -- Position text at centre-left
  (tw, _th) <- getTextSize txt
  setTextPosition txt (winW `div` 2 - tw `div` 2) (winH `div` 2 - 30)

  let ctx =
        AppCtx
          { ctxDevice = dev
          , ctxWindow = win
          , ctxPipeline = pipeline
          , ctxVertBuf = vb
          , ctxIdxBuf = ib
          , ctxTransferBuf = tb
          , ctxSampler = samp
          , ctxTextEngine = engine
          , ctxText = txt
          }

  runLoop ctx

  -- Cleanup
  destroyText txt
  destroyGPUTextEngine engine
  Font.free font
  sdlReleaseGPUTransferBuffer dev tb
  sdlReleaseGPUSampler dev samp
  sdlReleaseGPUBuffer dev ib
  sdlReleaseGPUBuffer dev vb
  sdlReleaseGPUGraphicsPipeline dev pipeline
  sdlReleaseWindowFromGPUDevice dev win
  sdlDestroyGPUDevice dev
  sdlDestroyWindow win
  Font.quit
  sdlQuit
  exitSuccess

-- ---------------------------------------------------------------------------
-- Pipeline construction
-- ---------------------------------------------------------------------------

buildPipeline :: SDLGPUDevice -> SDLGPUTextureFormat -> IO SDLGPUGraphicsPipeline
buildPipeline dev swapFmt = do
  vs <- loadShader dev "assets/shaders/shader.vert" SDL_GPU_SHADERSTAGE_VERTEX 0 1
  fs <- loadShader dev "assets/shaders/shader.frag" SDL_GPU_SHADERSTAGE_FRAGMENT 1 0

  let blendState =
        SDLGPUColorTargetBlendState
          { srcColorFactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
          , dstColorFactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
          , blendOp = SDL_GPU_BLENDOP_ADD
          , srcAlphaFactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA
          , dstAlphaFactor = SDL_GPU_BLENDFACTOR_DST_ALPHA
          , alphaOp = SDL_GPU_BLENDOP_ADD
          , writeMask = SDL_GPU_COLORCOMPONENT_R .|. SDL_GPU_COLORCOMPONENT_G .|. SDL_GPU_COLORCOMPONENT_B .|. SDL_GPU_COLORCOMPONENT_A
          , enableBlend = True
          , enableColorWrite = False
          }

  let colorTargetDesc =
        SDLGPUColorTargetDescription
          { targetFormat = swapFmt
          , targetBlendState = blendState
          }

  let vertexBufDesc =
        SDLGPUVertexBufferDescription
          { descSlot = 0
          , descPitch = 36 -- sizeof(Vertex)
          , descInputRate = SDL_GPU_VERTEXINPUTRATE_VERTEX
          , descInstanceStepRate = 0
          }

  -- layout: location 0 = float3 pos, location 1 = float4 color, location 2 = float2 uv
  let vertexAttribs =
        [ SDLGPUVertexAttribute{attribLocation = 0, attribSlot = 0, attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3, attribOffset = 0}
        , SDLGPUVertexAttribute{attribLocation = 1, attribSlot = 0, attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT4, attribOffset = 12}
        , SDLGPUVertexAttribute{attribLocation = 2, attribSlot = 0, attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT2, attribOffset = 28}
        ]

  let pipelineInfo =
        SDLGPUGraphicsPipelineCreateInfo
          { vertexShader = vs
          , fragmentShader = fs
          , vertexInputState =
              SDLGPUVertexInputState
                { inputVertexBuffers = [vertexBufDesc]
                , inputVertexAttribs = vertexAttribs
                }
          , primitiveType = SDL_GPU_PRIMITIVETYPE_TRIANGLELIST
          , rasterizerState = defaultRasterizer
          , multisampleState = defaultMultisample
          , depthStencilState = defaultDepthStencil
          , targetInfo =
              SDLGPUGraphicsPipelineTargetInfo
                { colorTargets = [colorTargetDesc]
                , depthStencilFormat = SDL_GPU_TEXTUREFORMAT_INVALID
                , hasDepthStencil = False
                }
          , pipelineProps = 0
          }

  mpipe <- sdlCreateGPUGraphicsPipeline dev pipelineInfo
  sdlReleaseGPUShader dev vs
  sdlReleaseGPUShader dev fs
  maybe (die "sdlCreateGPUGraphicsPipeline failed") return mpipe

-- ---------------------------------------------------------------------------
-- Main loop
-- ---------------------------------------------------------------------------

runLoop :: AppCtx -> IO ()
runLoop ctx = do
  quit <- processEvents
  unless quit $ do
    renderFrame ctx
    runLoop ctx

processEvents :: IO Bool
processEvents = do
  mev <- sdlPollEvent
  case mev of
    Nothing -> return False
    Just ev -> case ev of
      SDLEventQuit _ -> return True
      SDLEventKeyboard (SDLKeyboardEvent _ _ _ _ sc _ _ _ True _)
        | sc == SDL_SCANCODE_ESCAPE -> return True
        | sc == SDL_SCANCODE_Q -> return True
      _ -> processEvents

-- ---------------------------------------------------------------------------
-- Rendering
-- ---------------------------------------------------------------------------

renderFrame :: AppCtx -> IO ()
renderFrame AppCtx{..} = do
  -- Collect geometry from TTF draw sequences.
  seqs <- getGPUTextDrawData ctxText
  let (verts, idxs) = buildGeometry seqs (1, 1, 0, 1) -- yellow text
      nv = length verts
      ni = length idxs
  sdlLog $ "seqs=" ++ show (length seqs) ++ " verts=" ++ show nv ++ " idxs=" ++ show ni

  -- Use a single command buffer for both copy and render (matches C reference).
  mcmd <- sdlAcquireGPUCommandBuffer ctxDevice
  case mcmd of
    Nothing -> sdlLog "Failed to acquire command buffer"
    Just cmd -> do
      -- Upload geometry into the transfer buffer, then copy to GPU buffers.
      when (nv > 0 && ni > 0) $ do
        mptr <- sdlMapGPUTransferBuffer ctxDevice ctxTransferBuf False
        case mptr of
          Nothing -> sdlLog "Failed to map transfer buffer"
          Just ptr -> do
            pokeArray (castPtr ptr) verts
            pokeArray (castPtr (ptr `plusPtr` (maxVerts * 36))) idxs
            sdlUnmapGPUTransferBuffer ctxDevice ctxTransferBuf
        mcp <- sdlBeginGPUCopyPass cmd
        case mcp of
          Nothing -> sdlLog "Failed to begin copy pass"
          Just cp -> do
            sdlUploadToGPUBuffer
              cp
              (SDLGPUTransferBufferLocation ctxTransferBuf 0)
              (SDLGPUBufferRegion ctxVertBuf 0 (fromIntegral (nv * 36)))
              False
            sdlUploadToGPUBuffer
              cp
              (SDLGPUTransferBufferLocation ctxTransferBuf (fromIntegral (maxVerts * 36)))
              (SDLGPUBufferRegion ctxIdxBuf 0 (fromIntegral (ni * 4)))
              False
            sdlEndGPUCopyPass cp

      -- Render pass.
      msc <- sdlWaitAndAcquireGPUSwapchainTexture cmd ctxWindow
      case msc of
        Nothing -> sdlLog "Failed to acquire swapchain texture"
        Just (scTex, _w, _h) -> do
          let colorTarget =
                SDLGPUColorTargetInfo
                  { texture = scTex
                  , mipLevel = 0
                  , layerOrDepthPlane = 0
                  , clearColor = SDLFColor 0.1 0.1 0.2 1.0
                  , loadOp = SDL_GPU_LOADOP_CLEAR
                  , storeOp = SDL_GPU_STOREOP_STORE
                  , resolveTexture = Nothing
                  , resolveMipLevel = 0
                  , resolveLayer = 0
                  , targetCycle = False
                  , targetCycleResolve = False
                  }
          mrp <- sdlBeginGPURenderPass cmd [colorTarget] Nothing
          case mrp of
            Nothing -> sdlLog "Failed to begin render pass"
            Just rp -> do
              sdlBindGPUGraphicsPipeline rp ctxPipeline
              sdlBindGPUVertexBuffers rp 0 [SDLGPUBufferBinding ctxVertBuf 0]
              sdlBindGPUIndexBuffer rp (SDLGPUBufferBinding ctxIdxBuf 0) SDL_GPU_INDEXELEMENTSIZE_32BIT
              pushMatrices
                cmd
                (ortho2D (fromIntegral winW) (fromIntegral winH))
                identity4
              when (nv > 0 && ni > 0) $
                drawSequences rp cmd ctxSampler seqs 0 0
              sdlEndGPURenderPass rp

      submitted <- sdlSubmitGPUCommandBuffer cmd
      unless submitted $ sdlGetError >>= \e -> sdlLog ("Submit failed: " ++ e)

-- Build flat vertex + index lists from all draw sequences.
-- Indices are kept 0-relative per sequence; vertexOffset in the draw call
-- shifts each sequence to the correct base vertex in the combined buffer.
buildGeometry ::
  [GPUAtlasDrawSequence] ->
  (Float, Float, Float, Float) -> -- RGBA color
  ([Vertex], [CInt])
buildGeometry seqs (r, g, b, a) = foldl' addSeq ([], []) seqs
 where
  addSeq (vs, is) GPUAtlasDrawSequence{..} =
    let newVerts =
          zipWith
            ( \(SDLFPoint x y) (SDLFPoint u v) ->
                Vertex
                  { vx = x
                  , vy = y
                  , vz = 0
                  , vr = realToFrac r
                  , vg = realToFrac g
                  , vb = realToFrac b
                  , va = realToFrac a
                  , vu = u
                  , vv = v
                  }
            )
            xyVertices
            uvVertices
     in (vs ++ newVerts, is ++ drawIndices)

-- Issue draw calls for each sequence, each with its own atlas texture.
-- iOff is the firstIndex into the index buffer for this sequence.
-- vOff is the base vertex offset added to each 0-relative index.
drawSequences ::
  SDLGPURenderPass ->
  SDLGPUCommandBuffer ->
  SDLGPUSampler ->
  [GPUAtlasDrawSequence] ->
  Word32 -> -- running index offset
  Word32 -> -- running vertex offset
  IO ()
drawSequences _ _ _ [] _ _ = return ()
drawSequences rp _cmd samp (s : rest) iOff vOff = do
  let tex = SDLGPUTexture (atlasTexture s)
      numIdx = fromIntegral (length (drawIndices s))
      numVert = fromIntegral (length (xyVertices s))
  sdlBindGPUFragmentSamplers
    rp
    0
    [SDLGPUTextureSamplerBinding tex samp]
  sdlDrawGPUIndexedPrimitives rp numIdx 1 iOff vOff 0
  drawSequences rp _cmd samp rest (iOff + numIdx) (vOff + numVert)