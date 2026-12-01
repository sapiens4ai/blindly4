module System where

import Control.Monad (void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (catchE)
import Data.Maybe (isNothing)
import Foreign hiding (void)
import Foreign.C
import System.Environment (lookupEnv)

import Core
import Atspi
import FFI
import X11 (X11, foreground, withX11)

withSystem :: (X11 -> Blind a) -> Blind a
withSystem action = do
  wayland <- liftIO (lookupEnv "WAYLAND_DISPLAY")
  ensure (isNothing wayland) (Failure PermissionDenied "An X11 session is required" "Start an X11 session")
  withX11 $ \x -> do
    initialized <- liftIO atspiInit
    ensure (initialized `elem` [0, 1]) (Failure PermissionDenied "AT-SPI is unavailable" "blindly4 request-permission")
    liftIO (atspiSetTimeout callTimeoutMs callTimeoutMs)
    action x

callTimeoutMs :: CInt
callTimeoutMs = 2000

apps :: X11 -> Blind [AppInfo]
apps x = do
  active <- foreground x
  desktop >>= children >>= traverse (info active)
  where
    info active node = do
      pid <- owner node
      title <- name node
      pure (AppInfo pid title (active == Just pid))

permitted, prompt :: Blind Bool
permitted = status False
prompt = status True

status :: Bool -> Blind Bool
status write = catchE query (const (pure False))
  where
    query = do
      bus <- atspi (gBusGet sessionBus nullPtr)
      when write (void (call bus True))
      _ <- desktop
      reply <- call bus False
      liftIO $ do
        value <- gVariantChild reply 0 >>= gVariantUnbox
        boolean <- withCString "b" (gVariantIsType value)
        if boolean == 0 then pure False else (/= 0) <$> gVariantBool value
    sessionBus = 2
    call bus set = do
      let (method, suffix, result) = if set then ("Set", ",<true>", "()") else ("Get", "", "(v)")
          args = "('org.a11y.Status','IsEnabled'" ++ suffix ++ ")"
      [input, service, path, interface, member, expected] <- liftIO $ traverse newCString
        [args, "org.a11y.Bus", "/org/a11y/bus", "org.freedesktop.DBus.Properties", method, result]
      params <- atspi (gVariantParse nullPtr input nullPtr nullPtr)
      atspi (gBusCall bus service path interface member params (castPtr expected) 0 callTimeoutMs nullPtr)

wait :: Int -> Blind ()
wait ms = do
  context <- liftIO gContextNew
  attached <- liftIO $ do
    callback <- sourceCallback (\_ -> pure 0)
    source <- gTimeoutSource (fromIntegral ms)
    gSetCallback source callback nullPtr nullFunPtr
    gAttach source context
  ensure (attached /= 0) (unexpected "g_source_attach")
  dispatched <- liftIO (gIteration context 1)
  ensure (dispatched /= 0) (unexpected "g_main_context_iteration")

normalize :: Text -> Blind Text
normalize text = liftIO (withUtf8 text readNormalized) >>= orRefuse (unexpected "g_utf8_normalize")
  where
    readNormalized str = gNormalize str (-1) normalizeNFC >>= traverse readUtf8 . nullable
    normalizeNFC = 1
