module Platform (withDesktop) where

import Data.Set (singleton)

import Core
import Desktop.Raw (Raw (Raw))
import Clipboard
import Input
import System
import Uia

withDesktop :: (Desktop WinNode -> Blind a) -> Blind a
withDesktop action = withSystem $ \uia event -> do
  board <- clipboard
  action (Desktop profile (pure True) (pure True) apps foreground (pure . AppNode)
    (children uia windows) props (hasFocus uia) owner pidAt (wait event) normalize
    (Raw (activate uia) element (\effect -> inputGuard *> key focusedThread effect) (pure ()) cursor) (Just board))
  where
    profile = defaultProfile (KeyChord (singleton Ctrl) (KChar 'a'))
    element node effect = (owner node >>= requireIntegrity) *> rawElement node effect
    cursor effect = inputGuard *> pointer pixels effect
