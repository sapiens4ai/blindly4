module Core.Failure
  ( Slug (..)
  , Failure (..)
  , FailureMessage (..)
  , Blind
  , runBlind
  , refuse
  , require
  , ensure
  , orRefuse
  , withNext
  , unexpected, pidText, findHint, treeHint
  , notForeground
  , inspectHint
  , exitCodeOf
  , slugText
  ) where

import Control.Monad.Trans.Except (ExceptT, except, runExceptT, throwE, withExceptT)
import Data.Text (Text)
import qualified Data.Text as Text
import Core.Types

data Slug
  = UsageError
  | PermissionDenied
  | StalePath
  | NotForeground
  | FocusUnavailable
  | NotWritable
  | DraftMismatch
  | TargetMismatch
  | UnsupportedAction
  | ClickOutsideTarget
  | ClipboardBusy
  | Timeout
  | UnexpectedError
  deriving (Eq)

data Failure = Failure
  { failSlug :: Slug
  , failError :: Text
  , failNext :: Text
  }
  deriving (Eq)

newtype FailureMessage = FailureMessage Text
type Blind = ExceptT Failure IO

runBlind :: Blind a -> IO (Either Failure a)
runBlind = runExceptT

refuse :: Slug -> FailureMessage -> Text -> Blind a
refuse slug (FailureMessage message) next = throwE (Failure slug message next)

require :: Bool -> Failure -> Either Failure ()
require ok f = if ok then Right () else Left f
ensure :: Bool -> Failure -> Blind ()
ensure c f = except (require c f)

orRefuse :: Failure -> Maybe a -> Blind a
orRefuse failure = maybe (throwE failure) pure

withNext :: Text -> Blind a -> Blind a
withNext next = withExceptT update
  where
    update failure
      | failSlug failure `elem` [StalePath, NotForeground, PermissionDenied] = failure
      | otherwise = failure {failNext = next}

unexpected :: Text -> Failure
unexpected message = Failure UnexpectedError message "blindly4 apps"
pidText, findHint, treeHint :: Pid -> Text
findHint pid = "blindly4 find --pid " <> pidText pid
pidText = Text.pack . show . pidInt
treeHint pid = "blindly4 tree --pid " <> pidText pid

notForeground :: Pid -> Failure
notForeground pid = Failure NotForeground "Target application is not in the foreground" ("blindly4 activate --pid " <> pidText pid)

inspectHint :: Address -> Text
inspectHint (Address pid path) =
  treeHint pid <> " --path " <> pathArg <> " --depth 0"
  where
    rendered = renderPath path
    pathArg = if Text.null rendered then "''" else rendered

slugInfo :: Slug -> (Text, Int)
slugInfo = \case
  UsageError -> ("usage_error", 64)
  PermissionDenied -> ("permission_denied", 77)
  StalePath -> ("stale_path", 77)
  NotForeground -> ("not_foreground", 77)
  FocusUnavailable -> ("focus_unavailable", 77)
  NotWritable -> ("not_writable", 77)
  DraftMismatch -> ("draft_mismatch", 77)
  TargetMismatch -> ("target_mismatch", 77)
  UnsupportedAction -> ("unsupported_action", 77)
  ClickOutsideTarget -> ("click_outside_target", 77)
  ClipboardBusy -> ("clipboard_busy", 77)
  Timeout -> ("timeout", 77)
  UnexpectedError -> ("unexpected_error", 1)

slugText :: Slug -> Text
slugText = fst . slugInfo
exitCodeOf :: Slug -> Int
exitCodeOf = snd . slugInfo
