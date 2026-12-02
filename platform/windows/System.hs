module System where

import Control.Concurrent (runInBoundThread)
import Control.Monad (filterM, guard, void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..))
import Data.List (nub)
import Data.Maybe (catMaybes, listToMaybe)
import qualified Data.Text as Text
import Foreign hiding (void)
import Foreign.C
import Graphics.Win32.Key (isWindowEnabled)
import Graphics.Win32.Window (c_FindWindowEx, c_GetWindowLongPtr, getForegroundWindow, isWindowVisible)
import System.Win32.Event (wAIT_TIMEOUT, waitForSingleObject)
import System.Win32.Process (getCurrentProcess)

import Core
import FFI
import Uia

withSystem :: (Uia -> Ref -> Blind a) -> Blind a
withSystem use = ExceptT $ runInBoundThread $ runBlind $ do
  dpi <- liftIO (dpiAware (-4))
  com <- liftIO (if dpi == 0 then pure (-1) else coInitialize nullPtr 0)
  ensure (com >= 0) (unexpected "DPI or COM initialization failed")
  uia <- startUia
  event <- liftIO (createEvent nullPtr 0 0 nullPtr)
  ensure (event /= nullPtr) (unexpected "createEvent")
  use uia event

windowPid :: Ref -> IO (Maybe Pid)
windowPid hwnd = do
  cls <- allocaArray 256 $ \out -> className hwnd out 256 >>= peekCWStringLen . (out,) . fromIntegral
  inner <- if cls == frameClass then withCWString "Windows.UI.Core.CoreWindow" $ \name ->
    c_FindWindowEx hwnd nullPtr name nullPtr else pure nullPtr
  with 0 $ \out -> do
    void (windowProcess (if inner == nullPtr then hwnd else inner) out)
    validPid . fromIntegral <$> peek out
  where frameClass = "ApplicationFrameWindow"

rootPid :: Ref -> IO (Maybe Pid)
rootPid hwnd = ancestor hwnd 2 >>= windowPid

visibleWindows :: Blind [Ref]
visibleWindows = liftIO $ collect nodeBudgetMax nullPtr []
  where
    collect remaining previous refs
      | remaining == 0 = pure (reverse refs)
      | otherwise = do
          hwnd <- c_FindWindowEx nullPtr previous nullPtr nullPtr
          if hwnd == nullPtr then pure (reverse refs) else do
            shown <- visible hwnd
            collect (remaining - 1) hwnd (if shown then hwnd : refs else refs)
    visible hwnd = alloca $ \out -> do
      status <- windowAttribute hwnd 14 out 4
      if status < 0 then pure False else
        (&&) <$> isWindowVisible hwnd <*> ((== 0) <$> peek out)

windows :: Pid -> Blind [Ref]
windows pid = visibleWindows >>= liftIO . filterM (fmap (== Just pid) . windowPid)

apps :: Blind [AppInfo]
apps = do
  active <- foreground
  pids <- visibleWindows >>= liftIO . windowPids
  catMaybes <$> traverse (app active) pids
  where
    windowPids refs = do
      normal <- filterM (fmap (not . (`testBit` 7)) . flip c_GetWindowLongPtr (-20)) refs
      nub . catMaybes <$> traverse windowPid normal
    app active pid = liftIO $ withProcess pid $ \ref -> allocaArray 32768 $ \out ->
      with 32768 $ \size -> present (processImage ref 0 out size) $ do
        units <- peek size
        file <- Text.takeWhileEnd (/= '\\') . Text.pack <$> peekCWStringLen (out, fromIntegral units)
        let name = if ".exe" `Text.isSuffixOf` Text.toLower file then Text.dropEnd 4 file else file
        pure (AppInfo pid name (active == Just pid))

defaultDesktop :: IO Bool
defaultDesktop = fmap (== Just defaultName) $
  inputDesktop 0 0 1 >>= \desk -> allocaArray 8 $ \out ->
    present (userObjectInfo desk 2 (castPtr out) 16 nullPtr) (peekCWString out)
  where defaultName = "Default"

foreground :: Blind (Maybe Pid)
foreground = liftIO $ do
  normal <- defaultDesktop
  if not normal then pure Nothing else do
    hwnd <- getForegroundWindow
    active <- windowPid hwnd
    focused <- guiFocus >>= maybe (pure Nothing) rootPid
    pure (if active == focused then active else Nothing)

focusedThread :: Blind DWord
focusedThread = do
  hwnd <- liftIO guiFocus >>= orRefuse noFocus
  thread <- liftIO (windowProcess hwnd nullPtr)
  thread <$ ensure (thread /= 0) noFocus

pixels :: Point -> Maybe (Code, Code)
pixels (Point x y) = (,) <$> pixel x <*> pixel y
  where
    pixel n = round n <$ guard (finite n && n >= -2147483648 && n <= 2147483647)

pidAt :: Point -> Blind (Maybe Pid)
pidAt point = liftIO $ case pixels point of
  Nothing -> pure Nothing
  Just (x, y) -> do
    windowAt ((fromIntegral y `shiftL` 32) .|. fromIntegral (fromIntegral x :: DWord)) >>= rootPid

activate :: Uia -> Pid -> Blind ()
activate uia pid = do
  requireIntegrity pid
  refs <- windows pid >>= liftIO . filterM isWindowEnabled
  window <- orRefuse (Failure StalePath "No activatable window" "blindly4 apps") (listToMaybe refs)
  elementFromHandle uia window >>= flip rawElement ESetFocus

noFocus :: Failure
noFocus = Failure FocusUnavailable "No focused window" "blindly4 apps"

inputGuard :: Blind ()
inputGuard = foreground >>= orRefuse noFocus >>= requireIntegrity

requireIntegrity :: Pid -> Blind ()
requireIntegrity pid = do
  ours <- liftIO (getCurrentProcess >>= processIntegrity)
  target <- liftIO (withProcess pid processIntegrity)
  ensure (((<=) <$> target <*> ours) == Just True)
    (Failure PermissionDenied "processIntegrity" "blindly4 apps")

withProcess :: Pid -> (Ref -> IO (Maybe a)) -> IO (Maybe a)
withProcess pid use = openProcess 0x1000 0 (fromIntegral (pidInt pid)) >>= \ref ->
  if ref == nullPtr then pure Nothing else use ref

wait :: Ref -> Int -> Blind ()
wait event milliseconds = do
  status <- liftIO (waitForSingleObject event (fromIntegral milliseconds))
  ensure (status == wAIT_TIMEOUT) (unexpected "Could not wait for UI state")

normalize :: Text -> Blind Text
normalize text | Text.null text = pure text
normalize text = ExceptT $ withCWStringLen (Text.unpack text) $ \(ptr, units) -> do
  let call = normalizeString 1 ptr (fromIntegral units)
      err = Left (unexpected "NormalizeString")
  size <- call nullPtr 0
  if size <= 0 then pure err else allocaArray (fromIntegral size) $ \out -> do
    used <- call out size
    if used <= 0 then pure err else Right . Text.pack <$> peekCWStringLen (out, fromIntegral used)
