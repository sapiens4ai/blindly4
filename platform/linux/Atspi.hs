module Atspi where

import Control.Monad (filterM, forM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Foreign
import Foreign.C

import Core
import FFI

stale, timedOut, unsupported :: Failure
stale = Failure StalePath "Accessibility element disappeared or the application did not respond" "blindly4 apps"
timedOut = Failure Timeout "Application did not respond" "blindly4 apps"
unsupported = Failure UnsupportedAction "Accessibility action is unavailable" "blindly4 apps"

atspi :: (ErrorOut -> IO a) -> Blind a
atspi call = ExceptT $ alloca $ \out -> do
  poke out nullPtr
  result <- call out
  failure <- peek out
  if failure == nullPtr then pure (Right result) else do
    domain <- peekByteOff failure 0
    code <- peekByteOff failure 4 :: IO CInt
    timeoutDomain <- withCString "atspi_error" gQuark
    pure (Left (if domain == timeoutDomain && code == 1 then timedOut else stale))

readUtf8 :: CString -> IO Text
readUtf8 ptr = Text.decodeUtf8 <$> BS.packCString ptr

withUtf8 :: Text -> (CString -> IO a) -> IO a
withUtf8 = BS.useAsCString . Text.encodeUtf8

nullable :: Ptr a -> Maybe (Ptr a)
nullable ptr = if ptr == nullPtr then Nothing else Just ptr

readString :: (ErrorOut -> IO CString) -> Blind (Maybe Text)
readString = readCString readUtf8

readCString :: (CString -> IO a) -> (ErrorOut -> IO CString) -> Blind (Maybe a)
readCString readValue call = atspi call >>= liftIO . traverse readValue . nullable

desktop :: Blind Ref
desktop = liftIO (atspiDesktop 0) >>= orRefuse denied . nullable
  where denied = Failure PermissionDenied "AT-SPI desktop is unavailable" "blindly4 request-permission"

appRoot :: Pid -> Blind Ref
appRoot pid = desktop >>= childRefs >>= findApp
  where
    findApp [] = throwE stale
    findApp (node : rest) = do
      matches <- (== pid) <$> owner node
      if matches then pure node else findApp rest

children, childRefs :: Ref -> Blind [Ref]
children node = do
  role <- atspi (atspiRole node)
  if role == rolePassword then pure [] else do
    refs <- childRefs node
    if role == roleApplication then filterM showingWindow refs else pure refs
  where
    showingWindow child = do
      role <- atspi (atspiRole child)
      if role `elem` [roleDialog, roleFrame, roleWindow]
        then states child >>= ($ stateShowing)
        else pure False
    roleDialog = 16
    roleFrame = 23
    roleWindow = 69

childRefs node = do
  count <- childCount node
  forM [0 .. count - 1] $ \index ->
    atspi (atspiChild node index) >>= orRefuse stale . nullable

childCount :: Ref -> Blind CInt
childCount node = do
  count <- atspi (atspiCount node)
  ensure (count /= -1) timedOut
  boundedCount count

boundedCount :: CInt -> Blind CInt
boundedCount count = count <$ ensure (count >= 0 && count <= fromIntegral nodeBudgetMax) stale

owner :: Ref -> Blind Pid
owner = application depthMax
  where
    application 0 _ = throwE stale
    application remaining node = do
      role <- atspi (atspiRole node)
      parent <- if role == roleApplication then pure nullPtr else atspi (atspiParent node)
      if parent == nullPtr then process node else application (remaining - 1) parent
    process node = atspi (atspiPid node) >>= orRefuse stale . validPid . fromIntegral

name :: Ref -> Blind Text
name node = fromMaybe Text.empty <$> readString (atspiName node)

states :: Ref -> Blind (CInt -> Blind Bool)
states node = do
  flags <- liftIO (atspiClearCache node *> atspiStates node) >>= orRefuse stale . nullable
  let has = liftIO . fmap (/= 0) . atspiHasState flags
  defunct <- has stateDefunct
  ensure (not defunct) stale
  pure has
  where stateDefunct = 6

stateFlags :: Ref -> CInt -> Blind (CInt -> Blind Bool)
stateFlags node role
  | role == roleApplication = (pure . (== stateEnabled)) <$ childCount node
  | otherwise = states node

props :: Ref -> Blind Props
props node = do
  role <- atspi (atspiRole node)
  has <- stateFlags node role
  roleName <- readString (atspiRoleName node) >>= orRefuse stale . valid
    . mkRoleName . Text.map (\c -> if c == ' ' then '-' else c) . fromMaybe Text.empty
  editable <- has stateEditable
  text <- liftIO (atspiText node)
  component <- liftIO (atspiComponent node)
  indexed <- actions node
  let secret = role == rolePassword
      kind = if editable && text /= nullPtr then TextInput else OtherKind
  leaf <- if text == nullPtr || kind == TextInput then pure False else (== 0) <$> childCount node
  value <- if secret then pure Redacted else
    if kind == TextInput || leaf then maybe NoValue Value <$> readString (atspiGetText text 0 (-1))
      else pure NoValue
  enabled <- has stateEnabled
  focused <- has stateFocused
  selected <- has stateSelected
  writable <- if secret || not editable then pure False else (/= nullPtr) <$> liftIO (atspiEditable node)
  title <- readString (atspiName node)
  description <- readString (atspiDescription node)
  ident <- identifier node
  rect <- traverse frame (nullable component)
  pure Props
    { propKind = kind
    , propRole = roleName, propTitle = title, propDescription = description, propIdentifier = ident
    , propValue = value, propEnabled = enabled, propFocused = focused, propSelected = selected
    , propSettable = writable, propFrame = rect
    , propActions = map fst indexed ++ [ActScrollTo | component /= nullPtr]
    }
  where
    stateEditable = 7
    stateSelected = 23

identifier :: Ref -> Blind (Maybe Text)
identifier node = do
  attrs <- atspi (atspiAttributes node)
  liftIO $ if attrs == nullPtr then pure Nothing else
    withCString "id" $ \key -> gHashLookup attrs key >>= traverse readUtf8 . nullable

frame :: Ref -> Blind Rect
frame component = do
  rect <- atspi (atspiExtents component screenCoords) >>= orRefuse stale . nullable
  let coord = liftIO . fmap fromIntegral . peekElemOff rect
  Rect <$> coord 0 <*> coord 1 <*> coord 2 <*> coord 3
  where screenCoords = 0

actions :: Ref -> Blind [(Action, CInt)]
actions node = do
  iface <- liftIO (atspiAction node)
  if iface == nullPtr then pure [] else do
    count <- atspi (atspiActionCount iface) >>= boundedCount
    names <- forM [0 .. count - 1] $ \index -> do
      actionName <- readCString (fmap (map toLower) . peekCString) (atspiActionName iface index)
      pure (actionName, index)
    pure [(action, index) | (action, candidates) <- choices
                          , index <- take 1 (mapMaybe (\candidate -> lookup (Just candidate) names) candidates)]
  where
    choices = [(ActPress, ["click", "press", "activate"]), (ActShowMenu, ["showcontextmenu", "showmenu"])]

hasFocus :: Ref -> Blind Bool
hasFocus node = do
  has <- atspi (atspiRole node) >>= stateFlags node
  focused <- (&&) <$> has stateFocused <*> has stateShowing
  if focused then activeWindow depthMax node else pure False
  where
    stateActive = 1
    activeWindow 0 _ = pure False
    activeWindow remaining child = do
      parent <- atspi (atspiParent child)
      if parent == nullPtr then pure False else do
        role <- atspi (atspiRole parent)
        if role == roleApplication then states child >>= ($ stateActive)
          else activeWindow (remaining - 1) parent

rawElement :: Ref -> ElementEffect -> Blind ()
rawElement node effect = do
  result <- case effect of
    EPerform ActScrollTo -> component >>= \iface -> atspi (atspiScroll iface scrollAnywhere)
    EPerform action -> do
      index <- actions node >>= orRefuse unsupported . lookup action
      iface <- interface atspiAction
      atspi (atspiDoAction iface index)
    ESetFocus -> component >>= atspi . atspiGrabFocus
    ESetValue value -> do
      iface <- interface atspiEditable
      atspi (\out -> withUtf8 value (\text -> atspiSetText iface text out))
  ensure (result /= 0) unsupported
  where
    interface get = liftIO (get node) >>= orRefuse unsupported . nullable
    component = interface atspiComponent
    scrollAnywhere = 6
