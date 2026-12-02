module Uia
  ( Uia, WinNode (AppNode), startUia, children, props, hasFocus, owner
  , elementFromHandle, rawElement
  ) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT (..), except, withExceptT)
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Foreign hiding (void)
import Foreign.C

import Core
import FFI

data Uia = Uia Ref Ref
data WinNode = AppNode Pid | ElemNode Ref

stale, unsupported :: Failure
stale = Failure StalePath "Accessibility element unavailable" "blindly4 apps"
unsupported = Failure UnsupportedAction "Accessibility action unavailable" "blindly4 apps"

result :: Code -> Either Failure ()
result status
  | status >= 0 = Right ()
  | otherwise = Left $ case fromIntegral status :: DWord of
      0x80070005 -> Failure PermissionDenied "Target runs at a higher integrity level" "blindly4 apps"
      hr | hr `elem` [0x80131505, 0x80010001, 0x8001010a] ->
             Failure Timeout "Application did not respond" "blindly4 apps"
         | hr `elem` [0x80040204, 0x80131509, 0x80040200, 0x80004002, 0x80004001] -> unsupported
         | hr `elem` [0x800401f0, 0x8001010e, 0x80010106, 0x80040154, 0x80070057, 0x80004003] ->
             unexpected "Invalid UI Automation call"
         | otherwise -> stale

checked :: IO Code -> Blind ()
checked action = liftIO action >>= except . result

perform :: IO Code -> Blind ()
perform = withExceptT hint . checked
  where
    hint failure
      | failSlug failure == Timeout = failure {failError = "Application did not respond. The action may have occurred."}
      | otherwise = failure

output :: Storable a => a -> (Ptr a -> IO Code) -> Blind a
output initial call = ExceptT $ with initial $ \out ->
  call out >>= traverse (const (peek out)) . result

object :: (Ptr Ref -> IO Code) -> Blind Ref
object call = output nullPtr call >>= orRefuse stale . ptrToMaybe

startUia :: Blind Uia
startUia = do
  client <- object $ \out -> withGuid automationClass $ \clsid ->
    withGuid automationIid $ \iid -> coCreate clsid nullPtr 1 iid out
  extended <- query client automation2Iid
  mapM_ (\index -> checked (slot extended index >>= \f -> callTimeout f extended 2000)) [61, 63]
  Uia client <$> object (\out -> vt client 14 (\f -> call1 f client out))

query :: Ref -> Guid -> Blind Ref
query ref guid = object $ \out -> withGuid guid $ \iid -> vt ref 0 (\f -> call2 f ref iid out)

vt :: Ref -> Int -> (FunPtr a -> IO Code) -> IO Code
vt ref index call = slot ref index >>= call

elementFromHandle :: Uia -> Ref -> Blind WinNode
elementFromHandle (Uia client _) window = ElemNode <$> object (\out ->
  vt client 6 (\f -> call2 f client window out))

children :: Uia -> (Pid -> Blind [Ref]) -> WinNode -> Blind [WinNode]
children uia windows (AppNode pid) = do
  refs <- windows pid
  ensure (not (null refs)) stale
  traverse (elementFromHandle uia) refs
children (Uia _ walker) _ (ElemNode ref) = do
  secret <- password ref
  if secret == Just True then pure [] else next nodeBudgetMax 4 ref
  where
    next remaining index node = do
      child <- output nullPtr (\out -> vt walker index (\f -> call2 f walker node out))
      case ptrToMaybe child of
        Nothing -> pure []
        Just item -> do
          ensure (remaining > 0) stale
          (ElemNode item :) <$> next (remaining - 1) 6 item

property :: Ref -> Code -> (Word16 -> Ref -> Blind a) -> Blind a
property ref identifier readValue = ExceptT $ allocaBytesAligned 24 8 $ \variant -> do
  fillBytes variant 0 24
  runBlind $ do
    checked (slot ref 11 >>= \f -> callProperty f ref identifier ignoreDefault variant)
    tag <- liftIO (peekByteOff variant 0)
    readValue tag variant
  where ignoreDefault = if identifier == passwordId then 1 else 0

scalar :: Storable a => Word16 -> Ref -> Code -> Blind a
scalar expected ref identifier = property ref identifier $ \tag variant ->
  ensure (tag == expected) stale *> liftIO (peekByteOff variant 8)

flag :: Ref -> Code -> Blind Bool
flag ref identifier = readBool ref identifier >>= maybe (orRefuse stale Nothing) pure

passwordId :: Code
passwordId = 30019

password :: Ref -> Blind (Maybe Bool)
password ref = withExceptT (const stale) (readBool ref passwordId)

readBool :: Ref -> Code -> Blind (Maybe Bool)
readBool ref identifier = property ref identifier $ \tag variant ->
  if tag == 11 then Just . (/= (0 :: Int16)) <$> liftIO (peekByteOff variant 8) else pure Nothing

readBstr :: CWString -> IO Text
readBstr ptr = if ptr == nullPtr then pure Text.empty else
  bstrLength ptr >>= \units -> Text.pack <$> peekCWStringLen (ptr, fromIntegral units)

string :: Ref -> Code -> Blind (Maybe Text)
string ref identifier = property ref identifier $ \tag variant ->
  if tag == 8 then Just <$> liftIO (peekByteOff variant 8 >>= readBstr) else pure Nothing

bounds :: Ref -> Blind (Maybe Rect)
bounds ref = property ref 30001 $ \tag variant ->
  if tag /= 0x2005 then pure Nothing else do
    arr <- liftIO (peekByteOff variant 8) >>= orRefuse stale . ptrToMaybe
    dimensions <- liftIO (peekByteOff arr 0)
    count <- liftIO (peekByteOff arr 24)
    dataPtr <- liftIO (peekByteOff arr 16) >>= orRefuse stale . ptrToMaybe
    ensure (dimensions == (1 :: Word16) && count == (4 :: DWord)) stale
    values <- liftIO (peekArray 4 (castPtr dataPtr :: Ptr Double))
    case values of
      [x, y, width, height] -> pure (Just (Rect x y width height))
      _ -> orRefuse stale Nothing

patternFor :: Ref -> Code -> Guid -> Blind (Maybe Ref)
patternFor ref identifier guid = ptrToMaybe <$> output nullPtr attempt
  where
    attempt out = withGuid guid $ \iid -> do
      hr <- slot ref 14 >>= \f -> callPattern f ref identifier iid out
      pure (if (fromIntegral hr :: DWord) == 0x80040204 then 0 else hr)

textRange :: Ref -> Blind ElementValue
textRange patternRef = do
  range <- object (\out -> vt patternRef 7 (\f -> call1 f patternRef out))
  Value <$> ExceptT (with nullPtr $ \out -> do
    status <- slot range 12 >>= \f -> callCode f range (-1) out
    ptr <- peek out
    traverse (const (readBstr ptr)) (result status))

role :: Text -> Blind RoleName
role = except . either (const (Left stale)) Right . mkRoleName

roleFor :: Code -> Blind RoleName
roleFor identifier = role $ fromMaybe "control" $ lookup identifier $
  zip [50000..] (Text.words
    ("button calendar checkbox combobox edit hyperlink image listitem list menu menubar menuitem "
      <> "progressbar radiobutton scrollbar slider spinner statusbar tab tabitem text toolbar tooltip tree treeitem "
      <> "custom group thumb datagrid dataitem document splitbutton window pane header headeritem table titlebar "
      <> "separator semanticzoom appbar"))

props :: WinNode -> Blind Props
props (AppNode _) = do
  name <- role "application"
  pure (Props OtherKind name Nothing Nothing Nothing NoValue True False False False Nothing [])
props (ElemNode ref) = do
  secret <- password ref
  identifier <- scalar 3 ref 30003
  name <- roleFor identifier
  title <- string ref 30005
  description <- string ref 30159
  autoId <- string ref 30011
  enabled <- flag ref 30010
  focused <- flag ref 30008
  frame <- bounds ref
  selected <- flag ref 30079
  press <- flag ref 30031
  scroll <- flag ref 30035
  (value, writable, textual) <- case secret of
    Just True -> pure (Redacted, False, False)
    Just False -> valueProps ref
    Nothing -> pure (NoValue, False, False)
  let textRoles = map mkRoleName ["edit", "document"]
      kind = if textual && Right name `elem` textRoles then TextInput else OtherKind
      actions = [ActPress | press] ++ [ActShowMenu] ++ [ActScrollTo | scroll]
  pure (Props kind name title description autoId value enabled focused selected writable frame actions)

valueProps :: Ref -> Blind (ElementValue, Bool, Bool)
valueProps ref = do
  hasValue <- flag ref 30043
  if hasValue then do
    text <- maybe NoValue Value <$> string ref 30045
    writable <- not <$> flag ref 30046
    pure (text, writable, True)
  else
    patternFor ref 10014 textIid >>= maybe (pure (NoValue, False, False))
      (fmap (, False, True) . textRange)

hasFocus :: Uia -> WinNode -> Blind Bool
hasFocus _ (AppNode _) = pure False
hasFocus (Uia client _) (ElemNode node) = do
  focused <- flag node 30008
  if not focused then pure False else do
    actual <- output nullPtr (\out -> vt client 8 (\f -> call1 f client out))
    maybe (pure False) (\ref -> (/= 0) <$> output 0 (\out ->
      slot client 3 >>= \f -> callCompare f client ref node out)) (ptrToMaybe actual)

owner :: Uia -> (Ref -> IO (Maybe Pid)) -> WinNode -> Blind Pid
owner _ _ (AppNode pid) = pure pid
owner (Uia _ walker) rootPid (ElemNode ref) = hosted nodeBudgetMax ref >>= maybe reported pure
  where
    reported = scalar 3 ref 30002 >>= except . either (const (Left stale)) Right . mkPid
    hosted remaining node = do
      handle <- property node 30020 $ \tag variant ->
        if tag == 3 then liftIO (peekByteOff variant 8) else pure (0 :: Int32)
      if handle /= 0 then liftIO (rootPid (intPtrToPtr (fromIntegral handle))) else do
        parent <- output nullPtr (\out -> vt walker 3 (\f -> call2 f walker node out))
        case ptrToMaybe parent of
          Just next | remaining > 0 -> hosted (remaining - 1) next
          _ -> pure Nothing

rawElement :: WinNode -> ElementEffect -> Blind ()
rawElement (AppNode _) _ = orRefuse unsupported Nothing
rawElement (ElemNode ref) effect = case effect of
  ESetFocus -> action ref 3
  EPerform ActShowMenu -> query ref element3Iid >>= flip action 91
  EPerform ActPress -> required 10000 invokeIid >>= flip action 3
  EPerform ActScrollTo -> required 10017 scrollIid >>= flip action 3
  ESetValue value -> do
    target <- required 10002 valueIid
    ExceptT $ withCWStringLen (Text.unpack value) $ \(ptr, units) ->
      bstrAlloc ptr (fromIntegral units) >>= \text -> runBlind $ do
        ensure (text /= nullPtr) (unexpected "SysAllocStringLen")
        perform (vt target 3 (\f -> call1 f target text))
  where
    required identifier guid = patternFor ref identifier guid >>= orRefuse unsupported
    action target index = perform (slot target index >>= \f -> call0 f target)
