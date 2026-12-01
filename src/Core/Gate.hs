module Core.Gate where

import Control.Monad (unless, when)
import Control.Monad.Trans.Except (except)
import qualified Data.Text as Text

import Core
import Core.Guard
import Desktop.Raw

data Aim h = AtApp Pid | AtField Address h

await :: Desktop h -> (a -> Bool) -> Blind a -> Blind a
await d ready readValue = go attempts
  where
    Poll attempts interval = profPoll (dProfile d)
    go remaining = do
      value <- readValue
      if ready value || remaining <= 0 then pure value else do
        when (remaining > 1) (dWait d interval)
        go (remaining - 1)

activate :: Desktop h -> Pid -> Blind ()
activate d pid = do
  let inForeground = isForeground pid <$> dForeground d
  active <- inForeground
  unless active $ do
    rawActivate (dRaw d) pid
    becameActive <- await d id inForeground
    ensure becameActive (notForeground pid)

applyElement :: Desktop h -> Address -> h -> ElementEffect -> Blind ()
applyElement d addr node effect = do
  props <- dProps d node
  case effect of
    EPerform action -> withNext (inspectHint addr) (except (checkAction action Nothing props))
    ESetFocus -> pure ()
    ESetValue _ -> do
      ensure (isEditable props && propSettable props) (Failure NotWritable "Target value is not writable" (inspectHint addr))
      requireForeground d (addrPid addr)
  rawElement (dRaw d) node effect

applyPointer :: Desktop h -> Pid -> PointerEffect -> Blind ()
applyPointer d pid effect = do
  let point = case effect of
        IClick p -> p
        IHover p -> p
        IScroll p _ _ -> p
  hit <- dPidAt d point
  foreground <- dForeground d
  except (checkClick pid foreground hit)
  rawPointer (dRaw d) effect

applyKey :: Desktop h -> Aim h -> KeyEffect -> Blind ()
applyKey d aim effect = do
  case aim of
    AtApp pid -> requireForeground d pid
    AtField addr node -> do
      requireForeground d (addrPid addr)
      focused <- isFocus d node
      ensure focused (Failure FocusUnavailable "Target is not focused" (inspectHint addr))
  rawKey (dRaw d) effect

typeInField :: Desktop h -> Address -> h -> Typed -> Blind Bool
typeInField d addr node = go Text.empty . typedChunks
  where
    go _ [] = pure True
    go prefix (chunk : rest) = do
      let printed = prefix <> typedText chunk
      normalized <- canonical d printed
      let expected = either (const Nothing) Just (mkDraft normalized)
          wanted = maybe Empty (const Exact) expected
      applyKey d (AtField addr node) (IType chunk)
      status <- await d (== wanted) (entry expected <$> observe d node)
      if status == wanted then rawSettled (dRaw d) *> go printed rest else
        False <$ ensure (Text.null prefix && status == Empty) missing
    missing = Failure DraftMismatch "Text did not appear in the target field" (inspectHint addr)

requireForeground :: Desktop h -> Pid -> Blind ()
requireForeground d pid = do
  active <- isForeground pid <$> dForeground d
  ensure active (notForeground pid)
