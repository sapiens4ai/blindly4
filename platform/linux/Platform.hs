module Platform where

import Data.Set (singleton)

import Core
import Desktop.Raw (Raw (Raw))
import Atspi
import FFI (Ref)
import System
import X11

withDesktop :: (Desktop Ref -> Blind a) -> Blind a
withDesktop action = withSystem $ \x ->
  action (Desktop profile permitted prompt (apps x) (foreground x)
    appRoot children props hasFocus owner (pidAt x) wait normalize
    (Raw (activate x) rawElement (key x) (settled x) (pointer x)) Nothing)
  where
    profile = defaultProfile (KeyChord (singleton Ctrl) (KChar 'a'))
