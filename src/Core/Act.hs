module Core.Act where

import Control.Exception (SomeAsyncException, SomeException, fromException, mask, onException, throwIO, try, tryJust)
import Control.Monad (when)
import Control.Monad.Trans.Except (ExceptT (..), except, throwE)
import Data.Bifunctor (first)
import Data.Maybe (isJust, maybeToList)
import qualified Data.Set as Set
import qualified Data.Text as Text

import Core
import Core.Gate
import Core.Guard
import Core.Walk

data InputStrategy = ViaTyping Typed | ViaNativeWrite | ViaClipboard Clipboard

inputStrategies :: Desktop h -> Text -> [InputStrategy]
inputStrategies d text = [ViaTyping typed | Right typed <- [mkTyped text]]
  ++ [ViaNativeWrite] ++ map ViaClipboard (maybeToList (dClipboard d))

press :: Desktop h -> Address -> PressGuards -> Blind ()
press d addr@(Address pid targetPath) guards = do
  target <- case pgRequireDraft guards of
    Nothing -> resolve d addr
    Just draft@(DraftCheck path _) -> do
      checked <- checkDraft d pid draft
      if path == targetPath then pure checked else resolve d addr
  props <- dProps d target
  guardResult addr (checkAction ActPress (pgExpectDescription guards) props)
  when (isJust (pgRequireDraft guards)) (requireForeground d pid)
  applyElement d addr target (EPerform ActPress)

key :: Desktop h -> Pid -> KeyChord -> Maybe DraftCheck -> Blind ()
key d pid chord draft = do
  aim <- case draft of
    Nothing -> AtApp pid <$ activate d pid
    Just check@(DraftCheck path _) -> AtField (Address pid path) <$> checkDraft d pid check
  applyKey d aim (IKey chord)

checkDraft :: Desktop h -> Pid -> DraftCheck -> Blind h
checkDraft d pid (DraftCheck path expected) = do
  let addr = Address pid path
  node <- resolve d addr
  draft <- withNext (inspectHint addr) (canonicalDraft d (draftText expected))
  status <- await d (== Exact) $ do
    observed <- observe d node
    ensure (obsOwner observed == pid) (notForeground pid)
    pure (entry (Just draft) observed)
  guardResult addr (expect Exact status)
  pure node

canonicalDraft :: Desktop h -> Text -> Blind Draft
canonicalDraft d text = do
  normalized <- canonical d text
  except (first unexpected (mkDraft normalized))

guardResult :: Address -> Either Failure () -> Blind ()
guardResult addr = withNext (inspectHint addr) . except

frameCenter :: Address -> Props -> Blind Point
frameCenter addr = orRefuse (Failure UnsupportedAction "Element has no usable frame" (inspectHint addr)) . centerOf

input :: Desktop h -> Address -> Text -> Blind ClipboardOutcome
input d addr@(Address pid _) text = do
  node <- resolve d addr
  props <- dProps d node
  ensure (isEditable props) (Failure NotWritable "Target is not an editable text field" next)
  draft <- if Text.null text then pure Nothing else Just <$> withNext next (canonicalDraft d text)
  activate d pid
  applyElement d addr node ESetFocus
  observed <- await d hasFocus (observe d node)
  case entry Nothing observed of
    Other failure | failSlug failure == DraftMismatch -> do
      clear node observed
      let readStatus = entry Nothing <$> observe d node
      await d (== Empty) readStatus >>= guardResult addr . expect Empty
    status -> guardResult addr (expect Empty status)
  maybe (pure ClipboardUnused) (tryInput d addr node text) draft
  where
    next = inspectHint addr
    clear node observed
      | propSettable (obsProps observed) = applyElement d addr node (ESetValue Text.empty)
      | otherwise = do
          let sendKey = applyKey d (AtField addr node) . IKey
          sendKey (profSelectAll (dProfile d))
          sendKey (KeyChord Set.empty KBackspace)

tryInput :: Desktop h -> Address -> h -> Text -> Draft -> Blind ClipboardOutcome
tryInput d addr node text draft = go (inputStrategies d text)
  where
    send = applyKey d (AtField addr node)
    go [] = refuse DraftMismatch (FailureMessage "No input strategy entered the requested text") (inspectHint addr)
    go (strategy : rest) = do
      (matched, outcome) <- attempt strategy
      if matched then pure outcome else go rest
    attempt (ViaTyping typed) = plain (typeInField d addr node typed)
    attempt ViaNativeWrite = plain $ do
      settable <- propSettable <$> dProps d node
      when settable (applyElement d addr node (ESetValue text))
      finish
    attempt (ViaClipboard cb) =
      withClipboard cb text (send (IKey (cbPasteChord cb)) *> finish)
    plain action = (, ClipboardUnused) <$> action
    finish = await d (== Exact) (entry (Just draft) <$> observe d node) >>= \case
      Exact -> pure True
      Empty -> pure False
      Other failure -> withNext (inspectHint addr) (throwE failure)

withClipboard :: Clipboard -> Text -> Blind a -> Blind (a, ClipboardOutcome)
withClipboard cb text body = do
  expected <- cbChangeCount cb
  items <- cbCapture cb
  ExceptT $ mask $ \resume -> do
    let restoreOwned ours = runBlind (cbRestore cb ours items)
    written <- try (runBlind (cbWriteText cb expected text))
    case written of
      Left (PartialClipboardWrite ours reason) -> do
        _ <- tryJust synchronous (restoreOwned ours)
        either (pure . Left) throwIO reason
      Right (Left failure) -> pure (Left failure)
      Right (Right ours) -> do
        result <- resume (runBlind body) `onException` try @SomeException (restoreOwned ours)
        restored <- restoreOwned ours
        pure ((,) <$> result <*> restored)
  where
    synchronous failure
      | isJust (fromException @SomeAsyncException failure) = Nothing
      | otherwise = Just failure
