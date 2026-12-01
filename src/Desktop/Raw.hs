module Desktop.Raw (Raw (..)) where

import Core.Failure
import Core.Types

data Raw h element key pointer = Raw
  { rawActivate :: Pid -> Blind ()
  , rawElement :: h -> element -> Blind ()
  , rawKey :: key -> Blind ()
  , rawSettled :: Blind ()
  , rawPointer :: pointer -> Blind ()
  }
