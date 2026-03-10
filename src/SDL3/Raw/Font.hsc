{-# OPTIONS_GHC -Wno-missing-pattern-synonym-signatures #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -fno-warn-missing-signatures #-}

{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

module SDL3.Raw.Font
  (
    init,
    wasInit,
    quit,
    getVersion,
    Font,
    FontPath,
    PointSize,
    Free,
    Index,
    openFont,
    openFontIO,
    openFontWithProperties,
    closeFont,
    getFontStyle,
    setFontStyle,
    pattern TTF_STYLE_NORMAL,
    pattern TTF_STYLE_BOLD,
    pattern TTF_STYLE_ITALIC,
    pattern TTF_STYLE_UNDERLINE,
    pattern TTF_STYLE_STRIKETHROUGH,
    getFontOutline,
    setFontOutline,
    getFontHinting,
    setFontHinting,
    pattern TTF_HINTING_NORMAL,
    pattern TTF_HINTING_LIGHT,
    pattern TTF_HINTING_MONO,
    pattern TTF_HINTING_NONE,
    pattern TTF_HINTING_LIGHT_SUBPIXEL,
    getFontKerning,
    setFontKerning,
    fontHeight,
    fontAscent,
    fontDescent,
    fontLineSkip,
    fontFaces,
    fontFaceIsFixedWidth,
    fontFaceFamilyName,
    fontFaceStyleName,
    fontHasGlyph,
    glyphMetrics,
    getGlyphKerning,
    getStringSize,
    renderTextSolid,
    renderTextSolidWrapped,
    renderTextShaded,
    renderTextBlended,
    renderTextBlendedWrapped,
    renderTextLCD,
    renderGlyphSolid,
    renderGlyphShaded,
    renderGlyphBlended,
    renderGlyphLCD,
    TextEngine,
    Text,
    TextData,
    GPUAtlasDrawSequence(..),
    SubString(..),
    pattern TTF_DIRECTION_INVALID,
    pattern TTF_DIRECTION_LTR,
    pattern TTF_DIRECTION_RTL,
    pattern TTF_DIRECTION_TTB,
    pattern TTF_DIRECTION_BTT,
    pattern TTF_HORIZONTAL_ALIGN_INVALID,
    pattern TTF_HORIZONTAL_ALIGN_LEFT,
    pattern TTF_HORIZONTAL_ALIGN_CENTER,
    pattern TTF_HORIZONTAL_ALIGN_RIGHT,
    pattern TTF_IMAGE_INVALID,
    pattern TTF_IMAGE_ALPHA,
    pattern TTF_IMAGE_COLOR,
    pattern TTF_IMAGE_SDF,
    pattern TTF_GPU_TEXTENGINE_WINDING_INVALID,
    pattern TTF_GPU_TEXTENGINE_WINDING_CLOCKWISE,
    pattern TTF_GPU_TEXTENGINE_WINDING_COUNTER_CLOCKWISE,
    pattern TTF_SUBSTRING_DIRECTION_MASK,
    pattern TTF_SUBSTRING_TEXT_START,
    pattern TTF_SUBSTRING_LINE_START,
    pattern TTF_SUBSTRING_LINE_END,
    pattern TTF_SUBSTRING_TEXT_END,
    createGPUTextEngine,
    createGPUTextEngineWithProperties,
    getGPUTextDrawData,
    setGPUTextEngineWinding,
    getGPUTextEngineWinding,
    destroyGPUTextEngine,
    createText,
    destroyText,
    getTextProperties,
    updateText,
    setTextEngine,
    getTextEngine,
    setTextFont,
    getTextFont,
    setTextString,
    insertTextString,
    appendTextString,
    deleteTextString,
    getTextSize,
    setTextPosition,
    getTextPosition,
    setTextColor,
    getTextColor,
    setTextColorFloat,
    getTextColorFloat,
    setTextWrapWidth,
    getTextWrapWidth,
    setTextWrapWhitespaceVisible,
    textWrapWhitespaceVisible,
    setTextDirection,
    getTextDirection,
    setTextScript,
    getTextScript,
    getTextSubString,
    getTextSubStringForLine,
    getTextSubStringForPoint,
    getTextSubStringsForRange,
    getPreviousTextSubString,
    getNextTextSubString
  ) where

#include "SDL3_ttf/SDL_ttf.h"

import Foreign.C.String (CString)
import Foreign.C.Types (CChar, CFloat(..), CInt(..), CLong(..), CSize(..), CUInt(..), CUChar(..))
import Foreign.Ptr (Ptr)
import Foreign.Storable (Storable(..))
import Prelude hiding (init)
import SDL3.GPU (SDLGPUDevice, SDLGPUTexture)
import SDL3.IOStream (SDLIOStream)
import SDL3.Pixels (SDLColor)
import SDL3.Properties (SDLPropertiesID)
import SDL3.Rect (SDLFPoint, SDLRect)
import SDL3.Surface (SDLSurface)
import SDL3.Raw.Helper (liftF)

pattern TTF_STYLE_NORMAL        = #{const TTF_STYLE_NORMAL}
pattern TTF_STYLE_BOLD          = #{const TTF_STYLE_BOLD}
pattern TTF_STYLE_ITALIC        = #{const TTF_STYLE_ITALIC}
pattern TTF_STYLE_UNDERLINE     = #{const TTF_STYLE_UNDERLINE}
pattern TTF_STYLE_STRIKETHROUGH = #{const TTF_STYLE_STRIKETHROUGH}

pattern TTF_HINTING_NORMAL         = #{const TTF_HINTING_NORMAL}
pattern TTF_HINTING_LIGHT          = #{const TTF_HINTING_LIGHT}
pattern TTF_HINTING_MONO           = #{const TTF_HINTING_MONO}
pattern TTF_HINTING_NONE           = #{const TTF_HINTING_NONE}
pattern TTF_HINTING_LIGHT_SUBPIXEL = #{const TTF_HINTING_LIGHT_SUBPIXEL}

pattern TTF_DIRECTION_INVALID = #{const TTF_DIRECTION_INVALID}
pattern TTF_DIRECTION_LTR     = #{const TTF_DIRECTION_LTR}
pattern TTF_DIRECTION_RTL     = #{const TTF_DIRECTION_RTL}
pattern TTF_DIRECTION_TTB     = #{const TTF_DIRECTION_TTB}
pattern TTF_DIRECTION_BTT     = #{const TTF_DIRECTION_BTT}

pattern TTF_HORIZONTAL_ALIGN_INVALID = #{const TTF_HORIZONTAL_ALIGN_INVALID}
pattern TTF_HORIZONTAL_ALIGN_LEFT    = #{const TTF_HORIZONTAL_ALIGN_LEFT}
pattern TTF_HORIZONTAL_ALIGN_CENTER  = #{const TTF_HORIZONTAL_ALIGN_CENTER}
pattern TTF_HORIZONTAL_ALIGN_RIGHT   = #{const TTF_HORIZONTAL_ALIGN_RIGHT}

pattern TTF_IMAGE_INVALID = #{const TTF_IMAGE_INVALID}
pattern TTF_IMAGE_ALPHA   = #{const TTF_IMAGE_ALPHA}
pattern TTF_IMAGE_COLOR   = #{const TTF_IMAGE_COLOR}
pattern TTF_IMAGE_SDF     = #{const TTF_IMAGE_SDF}

pattern TTF_GPU_TEXTENGINE_WINDING_INVALID           = #{const TTF_GPU_TEXTENGINE_WINDING_INVALID}
pattern TTF_GPU_TEXTENGINE_WINDING_CLOCKWISE         = #{const TTF_GPU_TEXTENGINE_WINDING_CLOCKWISE}
pattern TTF_GPU_TEXTENGINE_WINDING_COUNTER_CLOCKWISE = #{const TTF_GPU_TEXTENGINE_WINDING_COUNTER_CLOCKWISE}

pattern TTF_SUBSTRING_DIRECTION_MASK = #{const TTF_SUBSTRING_DIRECTION_MASK}
pattern TTF_SUBSTRING_TEXT_START     = #{const TTF_SUBSTRING_TEXT_START}
pattern TTF_SUBSTRING_LINE_START     = #{const TTF_SUBSTRING_LINE_START}
pattern TTF_SUBSTRING_LINE_END       = #{const TTF_SUBSTRING_LINE_END}
pattern TTF_SUBSTRING_TEXT_END       = #{const TTF_SUBSTRING_TEXT_END}

data Font

data TextEngine

data TextData

data Text = Text
  { textString :: Ptr CChar,
    textNumLines :: CInt,
    textRefcount :: CInt,
    textInternal :: Ptr TextData
  }

instance Storable Text where
  sizeOf _ = #{size TTF_Text}
  alignment _ = #{alignment TTF_Text}
  peek p = Text
    <$> #{peek TTF_Text, text} p
    <*> #{peek TTF_Text, num_lines} p
    <*> #{peek TTF_Text, refcount} p
    <*> #{peek TTF_Text, internal} p
  poke p v = do
    #{poke TTF_Text, text} p (textString v)
    #{poke TTF_Text, num_lines} p (textNumLines v)
    #{poke TTF_Text, refcount} p (textRefcount v)
    #{poke TTF_Text, internal} p (textInternal v)

data GPUAtlasDrawSequence = GPUAtlasDrawSequence
  { seqAtlasTexture :: Ptr SDLGPUTexture,
    seqXY :: Ptr SDLFPoint,
    seqUV :: Ptr SDLFPoint,
    seqNumVertices :: CInt,
    seqIndices :: Ptr CInt,
    seqNumIndices :: CInt,
    seqImageType :: CInt,
    seqNext :: Ptr GPUAtlasDrawSequence
  }

instance Storable GPUAtlasDrawSequence where
  sizeOf _ = #{size TTF_GPUAtlasDrawSequence}
  alignment _ = #{alignment TTF_GPUAtlasDrawSequence}
  peek p = GPUAtlasDrawSequence
    <$> #{peek TTF_GPUAtlasDrawSequence, atlas_texture} p
    <*> #{peek TTF_GPUAtlasDrawSequence, xy} p
    <*> #{peek TTF_GPUAtlasDrawSequence, uv} p
    <*> #{peek TTF_GPUAtlasDrawSequence, num_vertices} p
    <*> #{peek TTF_GPUAtlasDrawSequence, indices} p
    <*> #{peek TTF_GPUAtlasDrawSequence, num_indices} p
    <*> fmap fromIntegral (#{peek TTF_GPUAtlasDrawSequence, image_type} p :: IO CInt)
    <*> #{peek TTF_GPUAtlasDrawSequence, next} p
  poke p v = do
    #{poke TTF_GPUAtlasDrawSequence, atlas_texture} p (seqAtlasTexture v)
    #{poke TTF_GPUAtlasDrawSequence, xy} p (seqXY v)
    #{poke TTF_GPUAtlasDrawSequence, uv} p (seqUV v)
    #{poke TTF_GPUAtlasDrawSequence, num_vertices} p (seqNumVertices v)
    #{poke TTF_GPUAtlasDrawSequence, indices} p (seqIndices v)
    #{poke TTF_GPUAtlasDrawSequence, num_indices} p (seqNumIndices v)
    #{poke TTF_GPUAtlasDrawSequence, image_type} p (fromIntegral (seqImageType v) :: CInt)
    #{poke TTF_GPUAtlasDrawSequence, next} p (seqNext v)

data SubString = SubString
  { subFlags :: CUInt,
    subOffset :: CInt,
    subLength :: CInt,
    subLineIndex :: CInt,
    subClusterIndex :: CInt,
    subRect :: SDLRect
  }

instance Storable SubString where
  sizeOf _ = #{size TTF_SubString}
  alignment _ = #{alignment TTF_SubString}
  peek p = SubString
    <$> #{peek TTF_SubString, flags} p
    <*> #{peek TTF_SubString, offset} p
    <*> #{peek TTF_SubString, length} p
    <*> #{peek TTF_SubString, line_index} p
    <*> #{peek TTF_SubString, cluster_index} p
    <*> #{peek TTF_SubString, rect} p
  poke p v = do
    #{poke TTF_SubString, flags} p (subFlags v)
    #{poke TTF_SubString, offset} p (subOffset v)
    #{poke TTF_SubString, length} p (subLength v)
    #{poke TTF_SubString, line_index} p (subLineIndex v)
    #{poke TTF_SubString, cluster_index} p (subClusterIndex v)
    #{poke TTF_SubString, rect} p (subRect v)

type FontPath = CString
type PointSize = CFloat
type Free = Bool
type Index = CLong

liftF "getVersion" "TTF_Version" [t|IO CInt|]
liftF "init" "TTF_Init" [t|IO Bool|]
liftF "wasInit" "TTF_WasInit" [t|IO CInt|]
liftF "quit" "TTF_Quit" [t|IO ()|]

liftF "openFont" "TTF_OpenFont" [t|FontPath -> PointSize -> IO (Ptr Font)|]
liftF "openFontIO" "TTF_OpenFontIO" [t|Ptr SDLIOStream -> Free -> PointSize -> IO (Ptr Font)|]
liftF "openFontWithProperties" "TTF_OpenFontWithProperties" [t|SDLPropertiesID -> IO (Ptr Font)|]
liftF "closeFont" "TTF_CloseFont" [t|Ptr Font -> IO ()|]

liftF "getFontStyle" "TTF_GetFontStyle" [t|Ptr Font -> IO CUInt|]
liftF "setFontStyle" "TTF_SetFontStyle" [t|Ptr Font -> CUInt -> IO ()|]
liftF "getFontOutline" "TTF_GetFontOutline" [t|Ptr Font -> IO CInt|]
liftF "setFontOutline" "TTF_SetFontOutline" [t|Ptr Font -> CInt -> IO Bool|]
liftF "getFontHinting" "TTF_GetFontHinting" [t|Ptr Font -> IO CInt|]
liftF "setFontHinting" "TTF_SetFontHinting" [t|Ptr Font -> CInt -> IO ()|]
liftF "getFontKerning" "TTF_GetFontKerning" [t|Ptr Font -> IO Bool|]
liftF "setFontKerning" "TTF_SetFontKerning" [t|Ptr Font -> Bool -> IO ()|]
liftF "fontHeight" "TTF_GetFontHeight" [t|Ptr Font -> IO CInt|]
liftF "fontAscent" "TTF_GetFontAscent" [t|Ptr Font -> IO CInt|]
liftF "fontDescent" "TTF_GetFontDescent" [t|Ptr Font -> IO CInt|]
liftF "fontLineSkip" "TTF_GetFontLineSkip" [t|Ptr Font -> IO CInt|]
liftF "fontFaces" "TTF_GetNumFontFaces" [t|Ptr Font -> IO CInt|]
liftF "fontFaceIsFixedWidth" "TTF_FontIsFixedWidth" [t|Ptr Font -> IO Bool|]
liftF "fontFaceFamilyName" "TTF_GetFontFamilyName" [t|Ptr Font -> IO CString|]
liftF "fontFaceStyleName" "TTF_GetFontStyleName" [t|Ptr Font -> IO CString|]
liftF "fontHasGlyph" "TTF_FontHasGlyph" [t|Ptr Font -> CUInt -> IO Bool|]
liftF "glyphMetrics" "TTF_GetGlyphMetrics" [t|Ptr Font -> CUInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO Bool|]
liftF "getGlyphKerning" "TTF_GetGlyphKerning" [t|Ptr Font -> CUInt -> CUInt -> Ptr CInt -> IO Bool|]

liftF "getStringSize" "TTF_GetStringSize" [t|Ptr Font -> CString -> CSize -> Ptr CInt -> Ptr CInt -> IO Bool|]

liftF "renderTextSolid" "TTF_RenderText_Solid_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderTextSolidWrapped" "TTF_RenderText_Solid_Wrapped_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> CInt -> IO (Ptr SDLSurface)|]
liftF "renderTextShaded" "TTF_RenderText_Shaded_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderTextBlended" "TTF_RenderText_Blended_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderTextBlendedWrapped" "TTF_RenderText_Blended_Wrapped_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> CInt -> IO (Ptr SDLSurface)|]
liftF "renderTextLCD" "TTF_RenderText_LCD_p" [t|Ptr Font -> CString -> CSize -> Ptr SDLColor -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderGlyphSolid" "TTF_RenderGlyph_Solid_p" [t|Ptr Font -> CUInt -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderGlyphShaded" "TTF_RenderGlyph_Shaded_p" [t|Ptr Font -> CUInt -> Ptr SDLColor -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderGlyphBlended" "TTF_RenderGlyph_Blended_p" [t|Ptr Font -> CUInt -> Ptr SDLColor -> IO (Ptr SDLSurface)|]
liftF "renderGlyphLCD" "TTF_RenderGlyph_LCD_p" [t|Ptr Font -> CUInt -> Ptr SDLColor -> Ptr SDLColor -> IO (Ptr SDLSurface)|]

liftF "createGPUTextEngine" "TTF_CreateGPUTextEngine" [t|Ptr SDLGPUDevice -> IO (Ptr TextEngine)|]
liftF "createGPUTextEngineWithProperties" "TTF_CreateGPUTextEngineWithProperties" [t|SDLPropertiesID -> IO (Ptr TextEngine)|]
liftF "getGPUTextDrawData" "TTF_GetGPUTextDrawData" [t|Ptr Text -> IO (Ptr GPUAtlasDrawSequence)|]
liftF "setGPUTextEngineWinding" "TTF_SetGPUTextEngineWinding" [t|Ptr TextEngine -> CInt -> IO ()|]
liftF "getGPUTextEngineWinding" "TTF_GetGPUTextEngineWinding" [t|Ptr TextEngine -> IO CInt|]
liftF "destroyGPUTextEngine" "TTF_DestroyGPUTextEngine" [t|Ptr TextEngine -> IO ()|]

liftF "createText" "TTF_CreateText" [t|Ptr TextEngine -> Ptr Font -> CString -> CSize -> IO (Ptr Text)|]
liftF "destroyText" "TTF_DestroyText" [t|Ptr Text -> IO ()|]
liftF "getTextProperties" "TTF_GetTextProperties" [t|Ptr Text -> IO SDLPropertiesID|]
liftF "updateText" "TTF_UpdateText" [t|Ptr Text -> IO Bool|]
liftF "setTextEngine" "TTF_SetTextEngine" [t|Ptr Text -> Ptr TextEngine -> IO Bool|]
liftF "getTextEngine" "TTF_GetTextEngine" [t|Ptr Text -> IO (Ptr TextEngine)|]
liftF "setTextFont" "TTF_SetTextFont" [t|Ptr Text -> Ptr Font -> IO Bool|]
liftF "getTextFont" "TTF_GetTextFont" [t|Ptr Text -> IO (Ptr Font)|]
liftF "setTextString" "TTF_SetTextString" [t|Ptr Text -> CString -> CSize -> IO Bool|]
liftF "insertTextString" "TTF_InsertTextString" [t|Ptr Text -> CInt -> CString -> CSize -> IO Bool|]
liftF "appendTextString" "TTF_AppendTextString" [t|Ptr Text -> CString -> CSize -> IO Bool|]
liftF "deleteTextString" "TTF_DeleteTextString" [t|Ptr Text -> CInt -> CInt -> IO Bool|]
liftF "getTextSize" "TTF_GetTextSize" [t|Ptr Text -> Ptr CInt -> Ptr CInt -> IO Bool|]
liftF "setTextPosition" "TTF_SetTextPosition" [t|Ptr Text -> CInt -> CInt -> IO Bool|]
liftF "getTextPosition" "TTF_GetTextPosition" [t|Ptr Text -> Ptr CInt -> Ptr CInt -> IO Bool|]
liftF "setTextColor" "TTF_SetTextColor" [t|Ptr Text -> CUChar -> CUChar -> CUChar -> CUChar -> IO Bool|]
liftF "getTextColor" "TTF_GetTextColor" [t|Ptr Text -> Ptr CUChar -> Ptr CUChar -> Ptr CUChar -> Ptr CUChar -> IO Bool|]
liftF "setTextColorFloat" "TTF_SetTextColorFloat" [t|Ptr Text -> CFloat -> CFloat -> CFloat -> CFloat -> IO Bool|]
liftF "getTextColorFloat" "TTF_GetTextColorFloat" [t|Ptr Text -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> Ptr CFloat -> IO Bool|]
liftF "setTextWrapWidth" "TTF_SetTextWrapWidth" [t|Ptr Text -> CInt -> IO Bool|]
liftF "getTextWrapWidth" "TTF_GetTextWrapWidth" [t|Ptr Text -> Ptr CInt -> IO Bool|]
liftF "setTextWrapWhitespaceVisible" "TTF_SetTextWrapWhitespaceVisible" [t|Ptr Text -> Bool -> IO Bool|]
liftF "textWrapWhitespaceVisible" "TTF_TextWrapWhitespaceVisible" [t|Ptr Text -> IO Bool|]
liftF "setTextDirection" "TTF_SetTextDirection" [t|Ptr Text -> CInt -> IO Bool|]
liftF "getTextDirection" "TTF_GetTextDirection" [t|Ptr Text -> IO CInt|]
liftF "setTextScript" "TTF_SetTextScript" [t|Ptr Text -> CUInt -> IO Bool|]
liftF "getTextScript" "TTF_GetTextScript" [t|Ptr Text -> IO CUInt|]
liftF "getTextSubString" "TTF_GetTextSubString" [t|Ptr Text -> CInt -> Ptr SubString -> IO Bool|]
liftF "getTextSubStringForLine" "TTF_GetTextSubStringForLine" [t|Ptr Text -> CInt -> Ptr SubString -> IO Bool|]
liftF "getTextSubStringForPoint" "TTF_GetTextSubStringForPoint" [t|Ptr Text -> CInt -> CInt -> Ptr SubString -> IO Bool|]
liftF "getTextSubStringsForRange" "TTF_GetTextSubStringsForRange" [t|Ptr Text -> CInt -> CInt -> Ptr CInt -> IO (Ptr (Ptr SubString))|]
liftF "getPreviousTextSubString" "TTF_GetPreviousTextSubString" [t|Ptr Text -> Ptr SubString -> Ptr SubString -> IO Bool|]
liftF "getNextTextSubString" "TTF_GetNextTextSubString" [t|Ptr Text -> Ptr SubString -> Ptr SubString -> IO Bool|]
