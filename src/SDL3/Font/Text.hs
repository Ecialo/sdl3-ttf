{-# LANGUAGE OverloadedStrings #-}

module SDL3.Font.Text (
    TextEngine (..),
    Text (..),
    SubString,
    createText,
    destroyText,
    updateText,
    getTextProperties,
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
    getPreviousTextSubString,
    getNextTextSubString,
) where

import Control.Exception (throwIO)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Text.Encoding (encodeUtf8)
import Foreign.C.Types (CChar, CFloat (..), CInt (..), CSize (..), CUChar, CUInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import SDL3.Error (sdlGetError)
import SDL3.Font (Font (..))
import SDL3.Pixels (SDLColor (..), SDLFColor (..))
import SDL3.Properties (SDLPropertiesID)

import qualified Data.Text as T
import qualified SDL3.Raw.Font as Raw

newtype TextEngine = TextEngine {unwrapTextEngine :: Ptr Raw.TextEngine}
    deriving (Eq, Show)

newtype Text = Text {unwrapText :: Ptr Raw.Text}
    deriving (Eq, Show)

type SubString = Raw.SubString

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

withTextLen :: T.Text -> (Ptr CChar -> CSize -> IO a) -> IO a
withTextLen t f =
    let bs = encodeUtf8 t
     in unsafeUseAsCStringLen bs $ \(ptr, len) -> f ptr (fromIntegral len)

createText :: (MonadIO m) => TextEngine -> Font -> T.Text -> m Text
createText (TextEngine engine) (Font font) txt =
    liftIO $ do
        ptr <- throwIfNullIO "SDL3.Font.Text.createText/TTF_CreateText" $
            withTextLen txt $
                \cstr len -> Raw.createText engine font cstr len
        pure (Text ptr)

destroyText :: (MonadIO m) => Text -> m ()
destroyText = Raw.destroyText . unwrapText

updateText :: (MonadIO m) => Text -> m ()
updateText (Text txt) = liftIO $ throwIfFalseIO "SDL3.Font.Text.updateText/TTF_UpdateText" (Raw.updateText txt)

getTextProperties :: (MonadIO m) => Text -> m SDLPropertiesID
getTextProperties = Raw.getTextProperties . unwrapText

setTextEngine :: (MonadIO m) => Text -> TextEngine -> m ()
setTextEngine (Text txt) (TextEngine engine) =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextEngine/TTF_SetTextEngine" (Raw.setTextEngine txt engine)

getTextEngine :: (MonadIO m) => Text -> m (Maybe TextEngine)
getTextEngine (Text txt) = liftIO $ do
    p <- Raw.getTextEngine txt
    pure $ if p == nullPtr then Nothing else Just (TextEngine p)

setTextFont :: (MonadIO m) => Text -> Font -> m ()
setTextFont (Text txt) (Font font) =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextFont/TTF_SetTextFont" (Raw.setTextFont txt font)

getTextFont :: (MonadIO m) => Text -> m (Maybe Font)
getTextFont (Text txt) = liftIO $ do
    p <- Raw.getTextFont txt
    pure $ if p == nullPtr then Nothing else Just (Font p)

setTextString :: (MonadIO m) => Text -> T.Text -> m ()
setTextString (Text txt) newText =
    liftIO $
        throwIfFalseIO "SDL3.Font.Text.setTextString/TTF_SetTextString" $
            withTextLen newText $
                \cstr len -> Raw.setTextString txt cstr len

insertTextString :: (MonadIO m) => Text -> Int -> T.Text -> m ()
insertTextString (Text txt) offset piece =
    liftIO $
        throwIfFalseIO "SDL3.Font.Text.insertTextString/TTF_InsertTextString" $
            withTextLen piece $
                \cstr len -> Raw.insertTextString txt (fromIntegral offset) cstr len

appendTextString :: (MonadIO m) => Text -> T.Text -> m ()
appendTextString (Text txt) piece =
    liftIO $
        throwIfFalseIO "SDL3.Font.Text.appendTextString/TTF_AppendTextString" $
            withTextLen piece $
                \cstr len -> Raw.appendTextString txt cstr len

deleteTextString :: (MonadIO m) => Text -> Int -> Int -> m ()
deleteTextString (Text txt) offset len =
    liftIO $
        throwIfFalseIO "SDL3.Font.Text.deleteTextString/TTF_DeleteTextString" $
            Raw.deleteTextString txt (fromIntegral offset) (fromIntegral len)

getTextSize :: (MonadIO m) => Text -> m (Int, Int)
getTextSize (Text txt) =
    liftIO $ alloca $ \w -> alloca $ \h -> do
        throwIfFalseIO "SDL3.Font.Text.getTextSize/TTF_GetTextSize" (Raw.getTextSize txt w h)
        (,) <$> (fromIntegral <$> peek w) <*> (fromIntegral <$> peek h)

setTextPosition :: (MonadIO m) => Text -> Int -> Int -> m ()
setTextPosition (Text txt) x y =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextPosition/TTF_SetTextPosition" (Raw.setTextPosition txt (fromIntegral x) (fromIntegral y))

getTextPosition :: (MonadIO m) => Text -> m (Int, Int)
getTextPosition (Text txt) =
    liftIO $ alloca $ \x -> alloca $ \y -> do
        throwIfFalseIO "SDL3.Font.Text.getTextPosition/TTF_GetTextPosition" (Raw.getTextPosition txt x y)
        (,) <$> (fromIntegral <$> peek x) <*> (fromIntegral <$> peek y)

setTextColor :: (MonadIO m) => Text -> SDLColor -> m ()
setTextColor (Text txt) (SDLColor r g b a) =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextColor/TTF_SetTextColor" (Raw.setTextColor txt (fromIntegral r) (fromIntegral g) (fromIntegral b) (fromIntegral a))

getTextColor :: (MonadIO m) => Text -> m SDLColor
getTextColor (Text txt) =
    liftIO $ alloca $ \r -> alloca $ \g -> alloca $ \b -> alloca $ \a -> do
        throwIfFalseIO "SDL3.Font.Text.getTextColor/TTF_GetTextColor" (Raw.getTextColor txt r g b a)
        SDLColor
            <$> (fromIntegral <$> (peek r :: IO CUChar))
            <*> (fromIntegral <$> (peek g :: IO CUChar))
            <*> (fromIntegral <$> (peek b :: IO CUChar))
            <*> (fromIntegral <$> (peek a :: IO CUChar))

setTextColorFloat :: (MonadIO m) => Text -> SDLFColor -> m ()
setTextColorFloat (Text txt) (SDLFColor r g b a) =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextColorFloat/TTF_SetTextColorFloat" (Raw.setTextColorFloat txt (CFloat r) (CFloat g) (CFloat b) (CFloat a))

getTextColorFloat :: (MonadIO m) => Text -> m SDLFColor
getTextColorFloat (Text txt) =
    liftIO $ alloca $ \r -> alloca $ \g -> alloca $ \b -> alloca $ \a -> do
        throwIfFalseIO "SDL3.Font.Text.getTextColorFloat/TTF_GetTextColorFloat" (Raw.getTextColorFloat txt r g b a)
        SDLFColor
            <$> (realToFrac <$> (peek r :: IO CFloat))
            <*> (realToFrac <$> (peek g :: IO CFloat))
            <*> (realToFrac <$> (peek b :: IO CFloat))
            <*> (realToFrac <$> (peek a :: IO CFloat))

setTextWrapWidth :: (MonadIO m) => Text -> Int -> m ()
setTextWrapWidth (Text txt) w =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextWrapWidth/TTF_SetTextWrapWidth" (Raw.setTextWrapWidth txt (fromIntegral w))

getTextWrapWidth :: (MonadIO m) => Text -> m Int
getTextWrapWidth (Text txt) =
    liftIO $ alloca $ \w -> do
        throwIfFalseIO "SDL3.Font.Text.getTextWrapWidth/TTF_GetTextWrapWidth" (Raw.getTextWrapWidth txt w)
        fromIntegral <$> peek w

setTextWrapWhitespaceVisible :: (MonadIO m) => Text -> Bool -> m ()
setTextWrapWhitespaceVisible (Text txt) visible =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextWrapWhitespaceVisible/TTF_SetTextWrapWhitespaceVisible" (Raw.setTextWrapWhitespaceVisible txt visible)

textWrapWhitespaceVisible :: (MonadIO m) => Text -> m Bool
textWrapWhitespaceVisible = Raw.textWrapWhitespaceVisible . unwrapText

setTextDirection :: (MonadIO m) => Text -> CInt -> m ()
setTextDirection (Text txt) dir =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextDirection/TTF_SetTextDirection" (Raw.setTextDirection txt dir)

getTextDirection :: (MonadIO m) => Text -> m CInt
getTextDirection = Raw.getTextDirection . unwrapText

setTextScript :: (MonadIO m) => Text -> CUInt -> m ()
setTextScript (Text txt) script =
    liftIO $ throwIfFalseIO "SDL3.Font.Text.setTextScript/TTF_SetTextScript" (Raw.setTextScript txt script)

getTextScript :: (MonadIO m) => Text -> m CUInt
getTextScript = Raw.getTextScript . unwrapText

getTextSubString :: (MonadIO m) => Text -> Int -> m SubString
getTextSubString (Text txt) offset =
    liftIO $ alloca $ \sub -> do
        throwIfFalseIO "SDL3.Font.Text.getTextSubString/TTF_GetTextSubString" (Raw.getTextSubString txt (fromIntegral offset) sub)
        peek sub

getTextSubStringForLine :: (MonadIO m) => Text -> Int -> m SubString
getTextSubStringForLine (Text txt) line =
    liftIO $ alloca $ \sub -> do
        throwIfFalseIO "SDL3.Font.Text.getTextSubStringForLine/TTF_GetTextSubStringForLine" (Raw.getTextSubStringForLine txt (fromIntegral line) sub)
        peek sub

getTextSubStringForPoint :: (MonadIO m) => Text -> Int -> Int -> m SubString
getTextSubStringForPoint (Text txt) x y =
    liftIO $ alloca $ \sub -> do
        throwIfFalseIO "SDL3.Font.Text.getTextSubStringForPoint/TTF_GetTextSubStringForPoint" (Raw.getTextSubStringForPoint txt (fromIntegral x) (fromIntegral y) sub)
        peek sub

getPreviousTextSubString :: (MonadIO m) => Text -> SubString -> m SubString
getPreviousTextSubString (Text txt) current =
    liftIO $ with current $ \cur -> alloca $ \prev -> do
        throwIfFalseIO "SDL3.Font.Text.getPreviousTextSubString/TTF_GetPreviousTextSubString" (Raw.getPreviousTextSubString txt cur prev)
        peek prev

getNextTextSubString :: (MonadIO m) => Text -> SubString -> m SubString
getNextTextSubString (Text txt) current =
    liftIO $ with current $ \cur -> alloca $ \next -> do
        throwIfFalseIO "SDL3.Font.Text.getNextTextSubString/TTF_GetNextTextSubString" (Raw.getNextTextSubString txt cur next)
        peek next
