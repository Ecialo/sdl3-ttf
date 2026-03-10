{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module SDL3.Font (
    initialize,
    version,
    quit,
    Font (..),
    PointSize,
    load,
    Index,
    loadIndex,
    decode,
    decodeIndex,
    free,
    Color,
    solid,
    shaded,
    blended,
    size,
    Style (..),
    getStyle,
    setStyle,
    Outline,
    getOutline,
    setOutline,
    Hinting (..),
    getHinting,
    setHinting,
    Kerning,
    getKerning,
    setKerning,
    isMonospace,
    familyName,
    styleName,
    height,
    ascent,
    descent,
    lineSkip,
    getKerningSize,
    glyphProvided,
    glyphIndex,
    glyphMetrics,
    solidGlyph,
    shadedGlyph,
    blendedGlyph,
    blendedWrapped,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Bits ((.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CFloat (..), CInt (..), CSize (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import GHC.Generics (Generic)
import SDL3.Error (sdlGetError)
import SDL3.IOStream (sdlIOFromConstMem)
import SDL3.Pixels (SDLColor (..))
import SDL3.Properties (
    sdlCreateProperties,
    sdlDestroyProperties,
    sdlSetBooleanProperty,
    sdlSetFloatProperty,
    sdlSetNumberProperty,
    sdlSetPointerProperty,
    sdlSetStringProperty,
 )
import SDL3.Surface (SDLSurface)

import qualified Data.Text as T
import qualified SDL3.Raw.Font as Raw

newtype Font = Font {unwrap :: Ptr Raw.Font}
    deriving (Eq, Show)

type PointSize = Float

type Index = Int

type Color = SDLColor

type Outline = Int

type Kerning = Bool

propFontFilename, propFontIOStream :: String
propFontFilename = "SDL_ttf.font.create.filename"
propFontIOStream = "SDL_ttf.font.create.iostream"

propFontSize, propFontFace :: String
propFontSize = "SDL_ttf.font.create.size"
propFontFace = "SDL_ttf.font.create.face"

propFontAutoClose :: String
propFontAutoClose = "SDL_ttf.font.create.iostream.autoclose"

throwSDL :: String -> IO a
throwSDL whereFrom = do
    err <- sdlGetError
    throwIO (userError (whereFrom ++ ": " ++ err))

throwIfNullIO :: String -> IO (Ptr a) -> IO (Ptr a)
throwIfNullIO whereFrom action = do
    ptr <- action
    if ptr == nullPtr then throwSDL whereFrom else pure ptr

throwIfFalseIO :: String -> IO Bool -> IO ()
throwIfFalseIO whereFrom action = do
    ok <- action
    unless ok (throwSDL whereFrom)

withTextLen :: Text -> (CString -> CSize -> IO a) -> IO a
withTextLen t f =
    let bs = encodeUtf8 t
     in unsafeUseAsCStringLen bs $ \(ptr, len) -> f ptr (fromIntegral len)

version :: (Integral a, MonadIO m) => m (a, a, a)
version = liftIO $ do
    v <- Raw.getVersion
    let i = fromIntegral v :: Int
        major = i `div` 1000000
        minor = (i `div` 1000) `mod` 1000
        patch = i `mod` 1000
    pure (fromIntegral major, fromIntegral minor, fromIntegral patch)

initialize :: (MonadIO m) => m ()
initialize = liftIO $ do
    initCount <- Raw.wasInit
    whenNotInitialized initCount
  where
    whenNotInitialized initCount =
        if initCount > 0
            then pure ()
            else throwIfFalseIO "SDL3.Font.initialize/TTF_Init" Raw.init

quit :: (MonadIO m) => m ()
quit = Raw.quit

load :: (MonadIO m) => FilePath -> PointSize -> m Font
load path pts =
    liftIO $ do
        ptr <- throwIfNullIO "SDL3.Font.load/TTF_OpenFont" $
            withCString path $
                \cpath -> Raw.openFont cpath (CFloat pts)
        pure (Font ptr)

loadIndex :: (MonadIO m) => FilePath -> PointSize -> Index -> m Font
loadIndex path pts idx =
    liftIO $ do
        props <- sdlCreateProperties
        _ <- sdlSetStringProperty props propFontFilename path
        _ <- sdlSetFloatProperty props propFontSize pts
        _ <- sdlSetNumberProperty props propFontFace (fromIntegral idx :: Int64)
        ptr <- throwIfNullIO "SDL3.Font.loadIndex/TTF_OpenFontWithProperties" (Raw.openFontWithProperties props)
        sdlDestroyProperties props
        pure (Font ptr)

decode :: (MonadIO m) => ByteString -> PointSize -> m Font
decode bytes pts =
    liftIO $
        unsafeUseAsCStringLen bytes $ \(ptr, len) -> do
            io <- sdlIOFromConstMem (castPtr ptr) (fromIntegral len)
            font <- throwIfNullIO "SDL3.Font.decode/TTF_OpenFontIO" (Raw.openFontIO io False (CFloat pts))
            pure (Font font)

decodeIndex :: (MonadIO m) => ByteString -> PointSize -> Index -> m Font
decodeIndex bytes pts idx =
    liftIO $
        unsafeUseAsCStringLen bytes $ \(ptr, len) -> do
            io <- sdlIOFromConstMem (castPtr ptr) (fromIntegral len)
            props <- sdlCreateProperties
            _ <- sdlSetPointerProperty props propFontIOStream (castPtr io)
            _ <- sdlSetBooleanProperty props propFontAutoClose False
            _ <- sdlSetFloatProperty props propFontSize pts
            _ <- sdlSetNumberProperty props propFontFace (fromIntegral idx :: Int64)
            font <- throwIfNullIO "SDL3.Font.decodeIndex/TTF_OpenFontWithProperties" (Raw.openFontWithProperties props)
            sdlDestroyProperties props
            pure (Font font)

free :: (MonadIO m) => Font -> m ()
free = Raw.closeFont . unwrap

solid :: (MonadIO m) => Font -> Color -> Text -> m (Ptr SDLSurface)
solid (Font font) color txt =
    liftIO $
        throwIfNullIO "SDL3.Font.solid/TTF_RenderText_Solid" $
            withTextLen txt $
                \cstr len -> with color $ \fg -> Raw.renderTextSolid font cstr len fg

shaded :: (MonadIO m) => Font -> Color -> Color -> Text -> m (Ptr SDLSurface)
shaded (Font font) fgColor bgColor txt =
    liftIO $
        throwIfNullIO "SDL3.Font.shaded/TTF_RenderText_Shaded" $
            withTextLen txt $ \cstr len ->
                with fgColor $ \fg ->
                    with bgColor $ \bg -> Raw.renderTextShaded font cstr len fg bg

blended :: (MonadIO m) => Font -> Color -> Text -> m (Ptr SDLSurface)
blended (Font font) color txt =
    liftIO $
        throwIfNullIO "SDL3.Font.blended/TTF_RenderText_Blended" $
            withTextLen txt $
                \cstr len -> with color $ \fg -> Raw.renderTextBlended font cstr len fg

blendedWrapped :: (MonadIO m) => Font -> Color -> Int -> Text -> m (Ptr SDLSurface)
blendedWrapped (Font font) color wrapLen txt =
    liftIO $
        throwIfNullIO "SDL3.Font.blendedWrapped/TTF_RenderText_Blended_Wrapped" $
            withTextLen txt $ \cstr len ->
                with color $ \fg -> Raw.renderTextBlendedWrapped font cstr len fg (fromIntegral wrapLen)

size :: (MonadIO m) => Font -> Text -> m (Int, Int)
size (Font font) txt =
    liftIO $
        withTextLen txt $ \cstr len ->
            alloca $ \w ->
                alloca $ \h -> do
                    throwIfFalseIO "SDL3.Font.size/TTF_GetStringSize" (Raw.getStringSize font cstr len w h)
                    w' <- fromIntegral <$> peek w
                    h' <- fromIntegral <$> peek h
                    pure (w', h')

fromMaskWith :: (Enum a, Bounded a) => (a -> CUInt) -> CUInt -> [a]
fromMaskWith toMask flags =
    [a | a <- [minBound ..], let m = toMask a, m == (m .&. flags)]

toMaskWith :: (a -> CUInt) -> [a] -> CUInt
toMaskWith toMask = foldr ((.|.) . toMask) 0

data Style
    = Bold
    | Italic
    | Underline
    | Strikethrough
    deriving (Eq, Enum, Ord, Bounded, Generic, Read, Show)

styleMask :: Style -> CUInt
styleMask = \case
    Bold -> fromIntegral Raw.TTF_STYLE_BOLD
    Italic -> fromIntegral Raw.TTF_STYLE_ITALIC
    Underline -> fromIntegral Raw.TTF_STYLE_UNDERLINE
    Strikethrough -> fromIntegral Raw.TTF_STYLE_STRIKETHROUGH

getStyle :: (MonadIO m) => Font -> m [Style]
getStyle = fmap (fromMaskWith styleMask) . Raw.getFontStyle . unwrap

setStyle :: (MonadIO m) => Font -> [Style] -> m ()
setStyle (Font font) = Raw.setFontStyle font . toMaskWith styleMask

getOutline :: (MonadIO m) => Font -> m Outline
getOutline = fmap fromIntegral . Raw.getFontOutline . unwrap

setOutline :: (MonadIO m) => Font -> Outline -> m ()
setOutline (Font font) outline =
    liftIO $ throwIfFalseIO "SDL3.Font.setOutline/TTF_SetFontOutline" (Raw.setFontOutline font (fromIntegral outline))

data Hinting
    = Normal
    | Light
    | Mono
    | None
    | LightSubpixel
    deriving (Eq, Enum, Ord, Bounded, Generic, Read, Show)

hintingToCInt :: Hinting -> CInt
hintingToCInt = \case
    Normal -> Raw.TTF_HINTING_NORMAL
    Light -> Raw.TTF_HINTING_LIGHT
    Mono -> Raw.TTF_HINTING_MONO
    None -> Raw.TTF_HINTING_NONE
    LightSubpixel -> Raw.TTF_HINTING_LIGHT_SUBPIXEL

cIntToHinting :: CInt -> Hinting
cIntToHinting = \case
    x | x == Raw.TTF_HINTING_NORMAL -> Normal
    x | x == Raw.TTF_HINTING_LIGHT -> Light
    x | x == Raw.TTF_HINTING_MONO -> Mono
    x | x == Raw.TTF_HINTING_NONE -> None
    _ -> LightSubpixel

getHinting :: (MonadIO m) => Font -> m Hinting
getHinting = fmap cIntToHinting . Raw.getFontHinting . unwrap

setHinting :: (MonadIO m) => Font -> Hinting -> m ()
setHinting (Font font) = Raw.setFontHinting font . hintingToCInt

getKerning :: (MonadIO m) => Font -> m Kerning
getKerning = Raw.getFontKerning . unwrap

setKerning :: (MonadIO m) => Font -> Kerning -> m ()
setKerning (Font font) = Raw.setFontKerning font

height :: (MonadIO m) => Font -> m Int
height = fmap fromIntegral . Raw.fontHeight . unwrap

ascent :: (MonadIO m) => Font -> m Int
ascent = fmap fromIntegral . Raw.fontAscent . unwrap

descent :: (MonadIO m) => Font -> m Int
descent = fmap fromIntegral . Raw.fontDescent . unwrap

lineSkip :: (MonadIO m) => Font -> m Int
lineSkip = fmap fromIntegral . Raw.fontLineSkip . unwrap

isMonospace :: (MonadIO m) => Font -> m Bool
isMonospace = Raw.fontFaceIsFixedWidth . unwrap

cStringToText :: CString -> IO Text
cStringToText = fmap T.pack . peekCString

familyName :: (MonadIO m) => Font -> m (Maybe Text)
familyName (Font font) = liftIO $ do
    cstr <- Raw.fontFaceFamilyName font
    if cstr == nullPtr then pure Nothing else Just <$> cStringToText cstr

styleName :: (MonadIO m) => Font -> m (Maybe Text)
styleName (Font font) = liftIO $ do
    cstr <- Raw.fontFaceStyleName font
    if cstr == nullPtr then pure Nothing else Just <$> cStringToText cstr

fromChar :: Char -> CUInt
fromChar = fromIntegral . fromEnum

glyphProvided :: (MonadIO m) => Font -> Char -> m Bool
glyphProvided (Font font) ch = Raw.fontHasGlyph font (fromChar ch)

glyphIndex :: (MonadIO m) => Font -> Char -> m (Maybe Int)
glyphIndex font ch =
    glyphProvided font ch >>= \case
        False -> pure Nothing
        True -> pure (Just (fromIntegral (fromChar ch)))

glyphMetrics :: (MonadIO m) => Font -> Char -> m (Maybe (Int, Int, Int, Int, Int))
glyphMetrics (Font font) ch =
    liftIO $
        alloca $ \minx ->
            alloca $ \maxx ->
                alloca $ \miny ->
                    alloca $ \maxy ->
                        alloca $ \advn -> do
                            ok <- Raw.glyphMetrics font (fromChar ch) minx maxx miny maxy advn
                            if not ok
                                then pure Nothing
                                else do
                                    a <- fromIntegral <$> peek minx
                                    b <- fromIntegral <$> peek maxx
                                    c <- fromIntegral <$> peek miny
                                    d <- fromIntegral <$> peek maxy
                                    e <- fromIntegral <$> peek advn
                                    pure (Just (a, b, c, d, e))

solidGlyph :: (MonadIO m) => Font -> Color -> Char -> m (Ptr SDLSurface)
solidGlyph (Font font) color ch =
    liftIO $
        throwIfNullIO "SDL3.Font.solidGlyph/TTF_RenderGlyph_Solid" $
            with color $
                \fg -> Raw.renderGlyphSolid font (fromChar ch) fg

shadedGlyph :: (MonadIO m) => Font -> Color -> Color -> Char -> m (Ptr SDLSurface)
shadedGlyph (Font font) fgColor bgColor ch =
    liftIO $
        throwIfNullIO "SDL3.Font.shadedGlyph/TTF_RenderGlyph_Shaded" $
            with fgColor $
                \fg -> with bgColor $ \bg -> Raw.renderGlyphShaded font (fromChar ch) fg bg

blendedGlyph :: (MonadIO m) => Font -> Color -> Char -> m (Ptr SDLSurface)
blendedGlyph (Font font) color ch =
    liftIO $
        throwIfNullIO "SDL3.Font.blendedGlyph/TTF_RenderGlyph_Blended" $
            with color $
                \fg -> Raw.renderGlyphBlended font (fromChar ch) fg

getKerningSize :: (MonadIO m) => Font -> Index -> Index -> m Int
getKerningSize (Font font) prevIndex index =
    liftIO $ alloca $ \kerning -> do
        throwIfFalseIO "SDL3.Font.getKerningSize/TTF_GetGlyphKerning" $
            Raw.getGlyphKerning font (fromIntegral prevIndex) (fromIntegral index) kerning
        fromIntegral <$> peek kerning
