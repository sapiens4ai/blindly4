module Platform where

import qualified Data.Set as Set

import Core
import Desktop.Raw
import qualified AX as AX
import Clipboard
import qualified Input as Input
import qualified System as System

withDesktop :: (Desktop AX.Node -> Blind a) -> Blind a
withDesktop action = System.withSystem $ \system mode -> action Desktop
  { dProfile = defaultProfile (KeyChord (Set.singleton Cmd) (KChar 'a'))
  , dHasPermission = System.hasPermission, dPromptPermission = System.promptPermission
  , dListApps = System.listApps, dForeground = System.foreground system mode
  , dAppRoot = fmap (`AX.Node` True) . AX.appRoot
  , dChildren = fmap (map (`AX.Node` False)) . AX.children . AX.elementRef, dProps = AX.props
  , dHasFocus = AX.hasFocus . AX.elementRef, dOwner = AX.owner . AX.elementRef
  , dPidAt = AX.pidAt system, dWait = System.wait mode, dNormalize = System.normalize
  , dRaw = Raw System.activate (AX.rawElement . AX.elementRef) Input.rawKey (pure ()) Input.rawPointer
  , dClipboard = Just clipboard
  }
