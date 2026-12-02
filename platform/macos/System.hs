module System where

import Control.Exception (bracket)
import Control.Monad (filterM, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), catchE)
import Foreign (allocaBytesAligned, fillBytes, nullPtr, peek)

import Core
import qualified AX as AX
import CF
import FFI

withSystem :: (Ref -> Ref -> Blind a) -> Blind a
withSystem action = ExceptT $ bracket objcAutoreleasePoolPush popPool $ \pool -> runBlind $ do
  ensure (pool /= nullPtr) (unexpected "objc_autoreleasePoolPush")
  confirm "NSApplicationLoad" nsApplicationLoad
  system <- created "AXUIElementCreateSystemWide" axCreateSystemWide
  let AX.Seconds limit = AX.messagingTimeout
  status <- liftIO (axSetMessagingTimeout system (realToFrac limit))
  ensure (status == AX.AXSuccess) (unexpected "AXUIElementSetMessagingTimeout")
  mode <- created "kCFRunLoopDefaultMode" (peek cfRunLoopDefaultMode)
  loop <- created "CFRunLoopGetMain" cfRunLoopGetMain
  source <- created "CFRunLoopSourceCreate" $ allocaBytesAligned 80 8 $ \context -> do
    fillBytes context 0 80
    cfRunLoopSourceCreate nullPtr 0 context
  liftIO (cfRunLoopAddSource loop source mode)
  action system mode
  where popPool pool = unless (pool == nullPtr) (objcAutoreleasePoolPop pool)

wait :: Ref -> Int -> Blind ()
wait mode milliseconds = do
  result <- liftIO (cfRunLoopRunInMode mode (fromIntegral milliseconds / 1000) 0)
  let runFinished = 1
  ensure (result /= runFinished) (unexpected "CFRunLoopRunInMode")

foreground :: Ref -> Ref -> Blind (Maybe Pid)
foreground system mode = do
  wait mode 1
  front <- liftIO (workspace >>= (`msg` "frontmostApplication") >>= processID)
  focused <- (AX.copyAttribute system "AXFocusedApplication" >>= traverse AX.owner)
    `catchE` const (pure Nothing)
  pure (if front == focused then front else Nothing)

activate :: Pid -> Blind ()
activate pid = AX.appRoot pid >>= (`AX.setTrue` "AXFrontmost")

listApps :: Blind [AppInfo]
listApps = do
  apps <- needed "NSWorkspace.runningApplications" (workspace >>= (`msg` "runningApplications") >>= readArray)
  regular <- liftIO (sel "activationPolicy" >>= \selector -> filterM (isRegular selector) apps)
  traverse appInfo regular
  where
    isRegular selector app = (== 0) <$> sendInteger app selector
    appInfo app = do
      pid <- needed "NSRunningApplication.processIdentifier" (processID app)
      name <- needed "NSRunningApplication.localizedName" (msg app "localizedName" >>= readString)
      active <- liftIO (sel "isActive" >>= sendBool app)
      pure (AppInfo pid name (active /= 0))

hasPermission :: Blind Bool
hasPermission = liftIO ((/= 0) <$> axIsProcessTrusted)

promptPermission :: Blind Bool
promptPermission = do
  key <- liftIO (peek axTrustedCheckOptionPrompt)
  value <- liftIO (peek cfBooleanTrue)
  settings <- createDictionary key value
  liftIO ((/= 0) <$> axIsProcessTrustedWithOptions settings)

normalize :: Text -> Blind Text
normalize text = do
  original <- createString text
  copy <- created "CFStringCreateMutableCopy" (cfStringCreateMutableCopy nullPtr 0 original)
  let formC = 2
  liftIO (cfStringNormalize copy formC)
  needed "CFStringGetBytes" (readString copy)

workspace :: IO Ref
workspace = cls "NSWorkspace" >>= (`msg` "sharedWorkspace")

processID :: Ref -> IO (Maybe Pid)
processID app = AX.validPid <$> (sel "processIdentifier" >>= sendPid app)
