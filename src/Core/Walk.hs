module Core.Walk where

import Control.Monad (foldM)

import Core

data Node = Node {nodePath :: Path, nodeProps :: Props}

resolveTarget :: Desktop h -> Target -> Blind Pid
resolveTarget d = \case
  TargetPid pid -> pure pid
  Foreground -> dForeground d >>= orRefuse (Failure NotForeground "No foreground application" "blindly4 apps")

resolve :: Desktop h -> Address -> Blind h
resolve d (Address pid path) = do
  root <- dAppRoot d pid
  foldM descend root (segments path)
  where
    descend node index = do
      children <- dChildren d node
      case drop index children of
        child : _ -> pure child
        [] -> refuse StalePath (FailureMessage "Child index is no longer available") (findHint pid)

scan :: Desktop h -> Int -> Int -> (Props -> Bool) -> Int -> Path -> h -> Blind ([Node], Bool)
scan d budget depth matches limit path root = do
  (_, _, found, cut) <- visit budget limit depth path root []
  pure (reverse found, cut)
  where
    visit nodes slots levels current node found = do
      props <- dProps d node
      let (open, collected) = if matches props then (slots - 1, Node current props : found) else (slots, found)
      if open == 0 && limit < budget then pure (nodes - 1, 0, collected, True)
      else descend (nodes - 1, open, collected, False) . zip [0..] =<< dChildren d node
      where
        descend state [] = pure state
        descend (left, open, collected, cut) ((index, child) : siblings)
          | left <= 0 || open == 0 || levels <= 0 = pure (left, open, collected, True)
          | otherwise = case childPath current index of
              Left _ -> pure (left, open, collected, True)
              Right next -> do
                (unused, slotsLeft, foundHere, childCut) <- visit left open (levels - 1) next child collected
                descend (unused, slotsLeft, foundHere, cut || childCut) siblings

matchesQuery :: Query -> Props -> Bool
matchesQuery query props =
  maybe True (== propRole props) (qRole query)
    && maybe True (\identifier -> propIdentifier props == Just identifier) (qIdentifier query)
    && contains (qTitle query) propTitle
    && contains (qDescription query) propDescription
    && contains (qValue query) (valueText . propValue)
    && (not (qFocused query) || propFocused props)
  where contains needle field = maybe True (containsCI field props) needle
