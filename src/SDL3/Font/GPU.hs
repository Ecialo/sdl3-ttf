module SDL3.Font.GPU (
    GPUAtlasDrawSequence (..),
    createGPUTextEngine,
    destroyGPUTextEngine,
    getGPUTextDrawData,
    setGPUTextEngineWinding,
    getGPUTextEngineWinding,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import SDL3.Error (sdlGetError)
import SDL3.Font.Text (Text (..), TextEngine (..))
import SDL3.GPU (SDLGPUDevice, SDLGPUTexture)
import SDL3.Rect (SDLFPoint)

import qualified SDL3.Raw.Font as Raw

data GPUAtlasDrawSequence = GPUAtlasDrawSequence
    { atlasTexture :: Ptr SDLGPUTexture
    , xyVertices :: [SDLFPoint]
    , uvVertices :: [SDLFPoint]
    , drawIndices :: [CInt]
    , imageType :: CInt
    }
    deriving (Eq, Show)

throwSDL :: String -> IO a
throwSDL whereFrom = do
    err <- sdlGetError
    throwIO (userError (whereFrom ++ ": " ++ err))

throwIfNullIO :: String -> IO (Ptr a) -> IO (Ptr a)
throwIfNullIO whereFrom action = do
    ptr <- action
    if ptr == nullPtr then throwSDL whereFrom else pure ptr

createGPUTextEngine :: (MonadIO m) => Ptr SDLGPUDevice -> m TextEngine
createGPUTextEngine device =
    liftIO $ TextEngine <$> throwIfNullIO "SDL3.Font.GPU.createGPUTextEngine/TTF_CreateGPUTextEngine" (Raw.createGPUTextEngine device)

destroyGPUTextEngine :: (MonadIO m) => TextEngine -> m ()
destroyGPUTextEngine (TextEngine engine) = Raw.destroyGPUTextEngine engine

setGPUTextEngineWinding :: (MonadIO m) => TextEngine -> CInt -> m ()
setGPUTextEngineWinding (TextEngine engine) = Raw.setGPUTextEngineWinding engine

getGPUTextEngineWinding :: (MonadIO m) => TextEngine -> m CInt
getGPUTextEngineWinding (TextEngine engine) = Raw.getGPUTextEngineWinding engine

getGPUTextDrawData :: (MonadIO m) => Text -> m [GPUAtlasDrawSequence]
getGPUTextDrawData (Text txt) =
    liftIO $ do
        headPtr <- Raw.getGPUTextDrawData txt
        traverseDrawSeq headPtr
  where
    traverseDrawSeq :: Ptr Raw.GPUAtlasDrawSequence -> IO [GPUAtlasDrawSequence]
    traverseDrawSeq p
        | p == nullPtr = pure []
        | otherwise = do
            rawSeq <- peek p
            let nVerts = fromIntegral (Raw.seqNumVertices rawSeq)
                nIdx = fromIntegral (Raw.seqNumIndices rawSeq)
            verts <- peekArray nVerts (Raw.seqXY rawSeq)
            uvs <- peekArray nVerts (Raw.seqUV rawSeq)
            idx <- peekArray nIdx (Raw.seqIndices rawSeq)
            let seqOut =
                    GPUAtlasDrawSequence
                        { atlasTexture = Raw.seqAtlasTexture rawSeq
                        , xyVertices = verts
                        , uvVertices = uvs
                        , drawIndices = idx
                        , imageType = Raw.seqImageType rawSeq
                        }
            rest <- traverseDrawSeq (Raw.seqNext rawSeq)
            pure (seqOut : rest)
