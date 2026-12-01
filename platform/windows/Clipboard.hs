module Clipboard (clipboard) where

import Control.Exception (bracket, throwIO, try)
import Control.Monad (mfilter, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import qualified Data.ByteString as BS
import Data.List (find)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf16LE)
import Foreign hiding (void)
import Foreign.C
import Graphics.Win32.GDI.Clip
  ( cF_UNICODETEXT, c_CloseClipboard, c_EmptyClipboard, c_EnumClipboardFormats, c_GetClipboardOwner
  , c_OpenClipboard, c_RegisterClipboardFormat, c_SetClipboardData
  )
import Graphics.Win32.Window (c_CreateWindowEx)
import System.Win32.Types (getLastError, setLastError)
import Text.Read (readMaybe)

import Core
import FFI

busy :: Failure
busy = Failure ClipboardBusy "Clipboard unavailable or changed" "blindly4 apps"

clipboard :: Blind Clipboard
clipboard = do
  owner <- liftIO $ withCWString "STATIC" $ \cls ->
    c_CreateWindowEx 0 cls nullPtr 0 0 0 0 0 (intPtrToPtr (-3)) nullPtr nullPtr nullPtr
  exclusion <- liftIO (withCWString "ExcludeClipboardContentFromMonitorProcessing" c_RegisterClipboardFormat)
  ensure (owner /= nullPtr && exclusion /= 0) (unexpected "Could not initialize clipboard")
  let write expected text = do
        written <- opened owner $ do
          now <- change
          ensure (now == expected) busy
          empty
          liftIO $ try $ runBlind $
            storeContents exclusion [(cF_UNICODETEXT, encodeUtf16LE text <> BS.pack [0,0])]
        ours <- change
        owned <- (== owner) <$> liftIO c_GetClipboardOwner
        let partial reason
              | owned = liftIO (throwIO (PartialClipboardWrite ours reason))
              | otherwise = either throwE (liftIO . throwIO) reason
        case written of
          Left exception -> partial (Right exception)
          Right (Left failure) -> partial (Left failure)
          Right (Right ()) -> ours <$ ensure owned busy
      restore expected items = opened owner $ do
        now <- change
        if now /= expected then pure ClipboardLeftForeign else do
          contents <- traverse parse (concat items)
          empty
          ClipboardRestored <$ storeContents exclusion contents
      parse (name, bytes) = orRefuse busy
        ((,bytes) <$> mfilter supported (readMaybe (Text.unpack name)))
  pure (Clipboard change (opened owner capture) write restore
    (KeyChord (Set.singleton Ctrl) (KChar 'v')))

change :: Blind ChangeCount
change = ChangeCount . fromIntegral <$> liftIO clipboardSequence

opened :: Ref -> Blind a -> Blind a
opened owner action = ExceptT $
  bracket (c_OpenClipboard owner) (\ok -> when ok (void c_CloseClipboard)) $ \ok ->
    if ok then runBlind action else pure (Left busy)

capture :: Blind ClipItems
capture = captureClipboard $ do
  formats <- lift (enumerate (65536 :: Int) 0)
  (:[]) <$> traverse readFormat (originals formats)
  where
    originals [] = []
    originals (f : rest) = case find (elem f) [[1,7,13],[2,8,17],[3,14]] of
      Nothing -> [f | f /= 9] ++ originals rest
      Just family -> fromMaybe f (lookup f [(2,8),(3,14)]) : originals (filter (`notElem` family) rest)

enumerate :: Int -> DWord -> Blind [DWord]
enumerate remaining previous = do
  ensure (remaining > 0) busy
  (format, status) <- liftIO $ do
    setLastError 0
    (,) <$> c_EnumClipboardFormats previous <*> getLastError
  if format == 0 then [] <$ ensure (status == 0) busy else
    (format :) <$> enumerate (remaining - 1) format

supported :: DWord -> Bool
supported format = format `elem` (1 : [4..8] ++ [10..17])
  || (format >= 0x300 && format <= 0x3ff)
  || (format >= 0xc000 && format <= 0xffff)

readFormat :: DWord -> ClipCapture (Text, BS.ByteString)
readFormat format = do
  lift (ensure (supported format) busy)
  handle <- liftIO (getClipData format)
  lift (ensure (handle /= nullPtr) busy)
  bytes <- if format == 14 then readMeta handle else readGlobal handle
  pure (Text.pack (show format), bytes)

readMeta :: Ref -> ClipCapture BS.ByteString
readMeta handle = do
  size <- liftIO (metaBits handle 0 nullPtr)
  lift (ensure (size /= 0) busy)
  count <- reserveClipboardBytes (fromIntegral size)
  lift $ ExceptT $ allocaBytes count $ \out -> do
    copied <- metaBits handle size out
    if copied /= size then pure (Left busy) else Right <$> BS.packCStringLen (castPtr out, count)

withLock :: Ref -> (Ref -> IO a) -> IO (Maybe a)
withLock handle use = bracket (globalLock handle) (\ptr -> when (ptr /= nullPtr) (void (globalUnlock handle))) $ \ptr ->
  if ptr == nullPtr then pure Nothing else Just <$> use ptr

readGlobal :: Ref -> ClipCapture BS.ByteString
readGlobal handle = do
  size <- liftIO (globalSize handle)
  lift (ensure (size /= 0) busy)
  count <- reserveClipboardBytes (fromIntegral size)
  lift $ liftIO (withLock handle (\ptr -> BS.packCStringLen (castPtr ptr, count))) >>= orRefuse busy

empty :: Blind ()
empty = liftIO c_EmptyClipboard >>= flip ensure busy

storeContents :: DWord -> [(DWord, BS.ByteString)] -> Blind ()
storeContents exclusion contents = do
  unless (exclusion `elem` map fst contents) (store (exclusion, BS.singleton 0))
  mapM_ store contents

store :: (DWord, BS.ByteString) -> Blind ()
store (format, bytes) = do
  success <- liftIO $ BS.useAsCStringLen bytes $ \(ptr, size) ->
    if format == 14 then
      newMetaFile (fromIntegral size) (castPtr ptr) >>= transfer
    else do
      handle <- globalAlloc 2 (fromIntegral size)
      if handle == nullPtr then pure False else do
        copied <- withLock handle (\out -> copyBytes out (castPtr ptr) size)
        case copied of
          Nothing -> False <$ globalFree handle
          Just () -> transfer handle
  ensure success (unexpected "Could not write clipboard format")
  where
    transfer handle =
      if handle == nullPtr then pure False else (/= nullPtr) <$> c_SetClipboardData format handle
