module Clipboard where

import Control.Exception (throwIO, try)
import Control.Monad (forM, forM_, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import Foreign.Ptr (castPtr, nullPtr)

import Core
import CF
import FFI

clipboard :: Clipboard
clipboard = Clipboard (withBoard changeCount) (withBoard capture)
  (\expected text -> withBoard (writeText expected text))
  (\expected items -> withBoard (restore expected items)) (KeyChord (Set.singleton Cmd) (KChar 'v'))

withBoard :: (Ref -> Blind a) -> Blind a
withBoard action = created "NSPasteboard.generalPasteboard" openBoard >>= action
  where openBoard = cls "NSPasteboard" >>= (`msg` "generalPasteboard")

changeCount :: Ref -> Blind ChangeCount
changeCount board = liftIO $ do
  count <- sel "changeCount" >>= sendInteger board
  pure (ChangeCount (fromIntegral count))

capture :: Ref -> Blind ClipItems
capture board = captureClipboard (readItems board "pasteboardItems" >>= traverse captureItem)
  where
    readItems ref name = lift (liftIO (msg ref name >>= readArray) >>= orRefuse busy)
    captureItem item = do
      types <- readItems item "types"
      selector <- liftIO (sel "dataForType:")
      forM types $ \ref -> do
        name <- lift (liftIO (readString ref) >>= orRefuse busy)
        datum <- liftIO (sendObjectArg item selector ref)
        contents <- readContents datum
        pure (name, contents)
    readContents datum = do
      size <- lift $ liftIO (readTyped cfDataGetTypeID datum (fmap Just . cfDataGetLength)) >>= orRefuse busy
      lift (ensure (size >= 0) busy)
      bytes <- reserveClipboardBytes (fromIntegral size)
      if bytes == 0 then pure BS.empty else do
        ptr <- liftIO (cfDataGetBytePtr datum)
        lift (ensure (ptr /= nullPtr) busy)
        liftIO (BS.packCStringLen (castPtr ptr, bytes))
    busy = Failure ClipboardBusy "A clipboard format could not be captured. Paste did not start." "blindly4 apps"

writeText :: ChangeCount -> Text -> Ref -> Blind ChangeCount
writeText expected text board = do
  kind <- createString "public.utf8-plain-text"
  value <- createString text
  selector <- liftIO (sel "setString:forType:")
  now <- changeCount board
  ensure (now == expected) (Failure ClipboardBusy "Clipboard changed before paste" "blindly4 apps")
  ours <- clear board
  liftIO $ do
    written <- try (runBlind (confirm "NSPasteboard.setString:forType:" (sendBoolArgs board selector value kind)))
    case written of
      Left exception -> throwIO (PartialClipboardWrite ours (Right exception))
      Right (Left failure) -> throwIO (PartialClipboardWrite ours (Left failure))
      Right (Right ()) -> pure ours

restore :: ChangeCount -> ClipItems -> Ref -> Blind ClipboardOutcome
restore expected items board = do
  now <- changeCount board
  if now == expected then ClipboardRestored <$ replace items board
  else pure ClipboardLeftForeign

replace :: ClipItems -> Ref -> Blind ()
replace items board = do
  void (clear board)
  itemClass <- liftIO (cls "NSPasteboardItem")
  refs <- traverse (buildItem itemClass) items
  array <- createArray refs
  confirm "NSPasteboard.writeObjects:" (sel "writeObjects:" >>= \selector -> sendBoolArg board selector array)
  where
    buildItem itemClass formats = do
      item <- created "NSPasteboardItem.new" (msg itemClass "new")
      selector <- liftIO (sel "setData:forType:")
      forM_ formats $ \(name, bytes) -> do
        kind <- createString name
        value <- createData bytes
        confirm "NSPasteboardItem.setData:forType:" (sendBoolArgs item selector value kind)
      pure item

clear :: Ref -> Blind ChangeCount
clear board = liftIO (ChangeCount . fromIntegral <$> (sel "clearContents" >>= sendInteger board))
