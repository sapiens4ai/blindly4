module Desktop where

import Control.Exception (Exception, SomeException, displayException)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, evalStateT, get, put)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word64)

import Core.Command
import Core.Failure
import Core.Types
import Desktop.Raw

data ElementEffect = EPerform Action | ESetFocus | ESetValue Text

data KeyEffect = IType Typed | IKey KeyChord
data PointerEffect = IClick Point | IHover Point | IScroll Point ScrollDir Count

data Desktop h = Desktop
  { dProfile :: PlatformProfile
  , dHasPermission :: Blind Bool
  , dPromptPermission :: Blind Bool
  , dListApps :: Blind [AppInfo]
  , dForeground :: Blind (Maybe Pid)
  , dAppRoot :: Pid -> Blind h
  , dChildren :: h -> Blind [h]
  , dProps :: h -> Blind Props
  , dHasFocus :: h -> Blind Bool
  , dOwner :: h -> Blind Pid
  , dPidAt :: Point -> Blind (Maybe Pid)
  , dWait :: Int -> Blind ()
  , dNormalize :: Text -> Blind Text
  , dRaw :: Raw h ElementEffect KeyEffect PointerEffect
  , dClipboard :: Maybe Clipboard
  }

newtype ChangeCount = ChangeCount Word64
  deriving (Eq)

data ClipboardOutcome = ClipboardUnused | ClipboardRestored | ClipboardLeftForeign

data PartialClipboardWrite = PartialClipboardWrite ChangeCount (Either Failure SomeException)

instance Show PartialClipboardWrite where
  show (PartialClipboardWrite _ reason) = either (Text.unpack . failError) displayException reason

instance Exception PartialClipboardWrite

type ClipItems = [[(Text, ByteString)]]

type ClipCapture = StateT Int Blind

captureClipboard :: ClipCapture ClipItems -> Blind ClipItems
captureClipboard capture = evalStateT capture (64 * 1024 * 1024)

reserveClipboardBytes :: Word64 -> ClipCapture Int
reserveClipboardBytes size = do
  remaining <- get
  lift $ ensure (size <= fromIntegral remaining) tooLarge
  let bytes = fromIntegral size
  bytes <$ put (remaining - bytes)
  where tooLarge = Failure ClipboardBusy "Clipboard is too large" "blindly4 apps"

data Clipboard = Clipboard
  { cbChangeCount :: Blind ChangeCount
  , cbCapture :: Blind ClipItems
  , cbWriteText :: ChangeCount -> Text -> Blind ChangeCount
  , cbRestore :: ChangeCount -> ClipItems -> Blind ClipboardOutcome
  , cbPasteChord :: KeyChord
  }

data Poll = Poll Int Int

data PlatformProfile = PlatformProfile
  { profDraftLimits :: Limits
  , profPoll :: Poll
  , profSelectAll :: KeyChord
  }

defaultProfile :: KeyChord -> PlatformProfile
defaultProfile = PlatformProfile (Limits treeDepthDefault nodeBudgetDefault) (Poll 50 20)
