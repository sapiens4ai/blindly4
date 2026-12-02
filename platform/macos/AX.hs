module AX where

import Control.Concurrent (threadDelay)
import Control.Monad (filterM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (except, throwE)
import Data.Foldable (traverse_)
import Data.Maybe (fromMaybe, isJust, isNothing)
import qualified Data.Text as Text
import Foreign (Ptr, Storable, alloca, nullPtr, peek)
import Foreign.C.Types (CInt)
import GHC.Clock (getMonotonicTime)

import Core hiding (validPid)
import qualified Core (validPid)
import CF
import FFI

data Node = Node { elementRef :: Ref, isRoot :: Bool }

data AXOp = Reading | Writing | Acting
  deriving (Eq)

newtype Seconds = Seconds Double
  deriving (Eq, Ord)

messagingTimeout, unreadyPoll :: Seconds
messagingTimeout = Seconds 2
unreadyPoll = Seconds 0.02

pattern AXSuccess, AXIllegalArgument, AXInvalidUIElement, AXCannotComplete :: CInt
pattern AXSuccess = 0
pattern AXIllegalArgument = -25201
pattern AXInvalidUIElement = -25202
pattern AXCannotComplete = -25204

pattern AXAttributeUnsupported, AXActionUnsupported, AXNotImplemented, AXAPIDisabled, AXNoValue :: CInt
pattern AXAttributeUnsupported = -25205
pattern AXActionUnsupported = -25206
pattern AXNotImplemented = -25208
pattern AXAPIDisabled = -25211
pattern AXNoValue = -25212

stale :: Maybe Pid -> Failure
stale pid = Failure StalePath "Accessibility element no longer exists" next
  where next = maybe "blindly4 apps" findHint pid

runningApplication :: Pid -> IO (Maybe Ref)
runningApplication pid = do
  running <- cls "NSRunningApplication"
  getApp <- sel "runningApplicationWithProcessIdentifier:"
  app <- sendObjectPid running getApp (fromIntegral (pidInt pid))
  terminated <- sel "isTerminated" >>= sendBool app
  pure (if terminated == 0 then nullable app else Nothing)

appRoot :: Pid -> Blind Ref
appRoot pid = do
  _ <- liftIO (runningApplication pid) >>= orRefuse (stale Nothing)
  root <- created "AXUIElementCreateApplication" (axCreateApplication (fromIntegral (pidInt pid)))
  root <$ copyAttribute root roleAttribute

readAX :: Storable a => Maybe Ref -> (Ptr a -> IO CInt) -> Blind (Maybe a)
readAX node call = do
  (status, result) <- liftIO (answered node call)
  unless (absentError status) (checkAX Reading node status)
  pure result

answered :: Storable a => Maybe Ref -> (Ptr a -> IO CInt) -> IO (CInt, Maybe a)
answered node call = getMonotonicTime >>= attempt
  where
    attempt started = do
      result@(status, _) <- peekStatus call
      elapsed <- subtract started <$> getMonotonicTime
      retry <- if status /= AXCannotComplete || Seconds (elapsed + pause) >= messagingTimeout
        then pure False else maybe (pure True) live node
      if retry then threadDelay (round (pause * 1000000)) *> attempt started else pure result
    live element = elementPid element >>= maybe (pure False) (fmap isJust . runningApplication)
    Seconds pause = unreadyPoll

readDiscovery :: Storable a => (Ptr a -> IO CInt) -> Blind (CInt, Maybe a)
readDiscovery call = do
  result@(status, _) <- liftIO (peekStatus call)
  checkDiscovery status
  pure result

checkDiscovery :: CInt -> Blind ()
checkDiscovery status = when (status == AXAPIDisabled) (checkAX Reading Nothing status)

peekStatus :: Storable a => (Ptr a -> IO CInt) -> IO (CInt, Maybe a)
peekStatus call = alloca $ \out -> do
  status <- call out
  result <- if status == AXSuccess then Just <$> peek out else pure Nothing
  pure (status, result)

absentError :: CInt -> Bool
absentError status = status `elem` [AXAttributeUnsupported, AXNotImplemented, AXNoValue]

checkAX :: AXOp -> Maybe Ref -> CInt -> Blind ()
checkAX operation node status = case status of
  AXSuccess -> pure ()
  AXInvalidUIElement -> readPid >>= throwE . stale
  AXCannotComplete -> do
    pid <- readPid
    dead <- liftIO (maybe (pure False) (fmap isNothing . runningApplication) pid)
    if dead then throwE (stale pid) else refuse Timeout (FailureMessage timeoutText) (maybe "blindly4 apps" treeHint pid)
  AXAPIDisabled -> refuse PermissionDenied (FailureMessage "Accessibility permission is denied") "blindly4 request-permission"
  AXActionUnsupported | operation /= Reading ->
    refuse UnsupportedAction (FailureMessage "Accessibility action is unavailable") "blindly4 apps"
  code | operation /= Reading && (absentError code || code == AXIllegalArgument) ->
    refuse NotWritable (FailureMessage "Accessibility attribute is not writable") "blindly4 apps"
  code -> throwE (unexpected ("Accessibility error " <> Text.pack (show code)))
  where
    readPid = liftIO (maybe (pure Nothing) elementPid node)
    timeoutText = if operation == Acting then "Application did not respond and the action may have occurred"
                  else "Application did not respond"

validPid :: CInt -> Maybe Pid
validPid = Core.validPid . fromIntegral

elementPid :: Ref -> IO (Maybe Pid)
elementPid node = (>>= validPid) . snd <$> peekStatus (axGetPid node)

copyAttribute :: Ref -> Text -> Blind (Maybe Ref)
copyAttribute node name = fmap (>>= nullable) $ createString name >>= readAX (Just node) . axCopyAttributeValue node

discoveryAttribute :: Ref -> Text -> Blind (CInt, Maybe Ref)
discoveryAttribute node name = createString name >>= readDiscovery . axCopyAttributeValue node

roleInfo :: Ref -> Blind (Maybe Text, Bool)
roleInfo node = do
  (_, roleRef) <- discoveryAttribute node roleAttribute
  role <- liftIO (maybe (pure Nothing) readString roleRef)
  (status, result) <- discoveryAttribute node "AXSubrole"
  if status /= AXSuccess && not (absentError status)
    then pure (role, True)
    else do
      let subroleRef = result >>= nullable
      subrole <- liftIO (maybe (pure Nothing) readString subroleRef)
      let secure = Just secureTextField `elem` [role, subrole]
          malformed = isJust subroleRef && isNothing subrole
      pure (role, secure || role == Just textField && malformed)

textField, secureTextField, staticText, appRole, roleAttribute, valueAttribute, placeholderAttribute, focusedAttribute :: Text
textField = "AXTextField"
secureTextField = "AXSecureTextField"
staticText = "AXStaticText"
appRole = "AXApplication"
roleAttribute = "AXRole"
valueAttribute = "AXValue"
placeholderAttribute = "AXPlaceholderValue"
focusedAttribute = "AXFocused"

children :: Ref -> Blind [Ref]
children node = do
  (role, secret) <- roleInfo node
  if secret then pure [] else do
    ordinary <- childArray node "AXChildren"
    extra <- if role == Just appRole
      then childArray node "AXWindows" >>= filterM (isExtra ordinary)
      else pure []
    pure (ordinary ++ extra)
  where
    isExtra ordinary window = foldr (different window) (pure True) ordinary
    different window child rest = same window child >>= \equal -> if equal then pure False else rest

childArray :: Ref -> Text -> Blind [Ref]
childArray node name = do
  attr <- createString name
  count <- fromMaybe 0 . snd <$> readDiscovery (axGetAttributeValueCount node attr)
  ensure (count <= fromIntegral nodeBudgetMax) (unexpected "Too many accessibility children")
  if count == 0 then pure [] else
    readDiscovery (axCopyAttributeValues node attr 0 count) >>= discoveryArray . snd

discoveryArray :: Maybe Ref -> Blind [Ref]
discoveryArray result = liftIO $ do
  array <- maybe (pure Nothing) readArray result
  case array of
    Nothing -> pure []
    Just refs -> pure refs

arrayResult :: Text -> [Ref] -> Maybe Ref -> Blind [Ref]
arrayResult call absent result = maybe (pure absent) (needed call . readArray) (result >>= nullable)

props :: Node -> Blind Props
props element = do
  let node = elementRef element
  (role, secret) <- roleInfo node
  roleName <- except (either (Left . unexpected) Right (mkRoleName (fromMaybe "AXUnknown" role)))
  field <- propBatch node (not secret && isJust role)
  let kind = if role `elem` map Just [textField, "AXTextArea", "AXComboBox"] then TextInput else OtherKind
      writable
        | isRoot element || secret || kind /= TextInput = pure False
        | otherwise = settable node
  shown <- readValue secret (field DisplayValue)
  hint <- placeholder role (field EditableAncestor) shown
  described <- readText (field Description)
  let (value, description) = maybe (shown, described) (\text -> (NoValue, Just text)) hint
  Props kind roleName <$> readText (field Title) <*> pure description
    <*> readIdentifier (field Identifier) (field DOMIdentifier) <*> pure value
    <*> flag True (field Enabled) <*> flag False (field Focused) <*> flag False (field Selected)
    <*> writable <*> liftIO (frame (field Position) (field Size)) <*> actionNames node
  where
    readText = liftIO . readString
    readIdentifier identifier domID = readText identifier >>= maybe (readText domID) (pure . Just)
    readValue secret ref = if secret then pure Redacted else maybe NoValue Value <$> readText ref
    flag def = liftIO . fmap (fromMaybe def) . readBool
    frame position size = liftA2 toRect <$> readAXPair 1 position <*> readAXPair 2 size
    toRect (x, y) (width, height) = Rect x y width height

placeholder :: Maybe Text -> Ref -> ElementValue -> Blind (Maybe Text)
placeholder role ancestorRef = \case
  Value text | role == Just staticText -> do
    ancestor <- liftIO (readTyped axUIElementGetTypeID ancestorRef (pure . Just))
    maybe (pure Nothing) (hinted text) ancestor
  _ -> pure Nothing
  where
    hinted text ancestor = do
      content <- discoveryText ancestor valueAttribute
      hint <- discoveryText ancestor placeholderAttribute
      pure (if content == Just Text.empty && hint == Just text then hint else Nothing)
    discoveryText node name = discoveryAttribute node name >>= liftIO . maybe (pure Nothing) readString . snd

data BatchField = Title | Description | Identifier | DOMIdentifier | Enabled | Focused | Selected | Position | Size
  | EditableAncestor | DisplayValue
  deriving (Eq)

propBatch :: Ref -> Bool -> Blind (BatchField -> Ref)
propBatch node includeValue = do
  names <- traverse (createString . fst) attributes
  array <- createArray names
  refs <- readDiscovery (axCopyMultipleAttributeValues node array 0) >>= discoveryArray . snd
  traverse_ checkProperty refs
  let fields = if length refs == length attributes then zip (map snd attributes) refs else []
  pure (\field -> fromMaybe nullPtr (lookup field fields))
  where
    attributes = [("AXTitle", Title), ("AXDescription", Description), ("AXIdentifier", Identifier)
                 , ("AXDOMIdentifier", DOMIdentifier), ("AXEnabled", Enabled), (focusedAttribute, Focused)
                 , ("AXSelected", Selected), ("AXPosition", Position), ("AXSize", Size)
                 , ("AXEditableAncestor", EditableAncestor)]
                 ++ [(valueAttribute, DisplayValue) | includeValue]

checkProperty :: Ref -> Blind ()
checkProperty ref = do
  status <- liftIO $ readTyped axValueGetTypeID ref $ \value -> do
    kind <- axValueGetType value
    if kind /= axErrorValueType then pure Nothing else
      alloca $ \out -> do
        ok <- axValueGetValue value axErrorValueType out
        if ok == 0 then pure Nothing else Just <$> peek out
  traverse_ checkDiscovery status
  where axErrorValueType = 5

settable :: Ref -> Blind Bool
settable node = do
  attribute <- createString valueAttribute
  (status, result) <- liftIO (answered (Just node) (axIsAttributeSettable node attribute))
  unless (status == AXAttributeUnsupported) (checkAX Reading (Just node) status)
  pure (maybe False (/= 0) result)

actionNames :: Ref -> Blind [Action]
actionNames node = do
  refs <- readAX (Just node) (axCopyActionNames node) >>= arrayResult "AXUIElementCopyActionNames" []
  names <- liftIO (traverse readString refs)
  pure [action | action <- [minBound .. maxBound], Just (axAction action) `elem` names]

axAction :: Action -> Text
axAction = \case
  ActPress -> "AXPress"
  ActShowMenu -> "AXShowMenu"
  ActScrollTo -> "AXScrollToVisible"

rawElement :: Ref -> ElementEffect -> Blind ()
rawElement node = \case
  EPerform action -> do
    name <- createString (axAction action)
    liftIO (axPerformAction node name) >>= checkAX Acting (Just node)
  ESetFocus -> setTrue node focusedAttribute
  ESetValue value -> createString value >>= setAttribute node valueAttribute

setTrue :: Ref -> Text -> Blind ()
setTrue node attribute = liftIO (peek cfBooleanTrue) >>= setAttribute node attribute

setAttribute :: Ref -> Text -> Ref -> Blind ()
setAttribute node attribute value = do
  name <- createString attribute
  liftIO (axSetAttributeValue node name value) >>= checkAX Writing (Just node)

hasFocus :: Ref -> Blind Bool
hasFocus node = owner node >>= focused >>= maybe (pure False) (same node)

focused :: Pid -> Blind (Maybe Ref)
focused pid = appRoot pid >>= (`copyAttribute` "AXFocusedUIElement")

same :: Ref -> Ref -> Blind Bool
same left right = liftIO ((/= 0) <$> cfEqual left right)

owner :: Ref -> Blind Pid
owner node = readAX Nothing (axGetPid node)
  >>= orRefuse (unexpected "AXUIElementGetPid") . (>>= validPid)

pidAt :: Ref -> Point -> Blind (Maybe Pid)
pidAt system (Point x y) = readAX Nothing (axCopyElementAtPosition system (realToFrac x) (realToFrac y))
  >>= traverse owner . (>>= nullable)
