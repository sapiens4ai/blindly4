module Core.Guard where

import Data.Ix (inRange)
import qualified Data.Text as Text

import Core

data Observation = Observation
  { obsProps :: Props
  , obsDescendantText :: [Text]
  , obsIsAppFocus :: Bool
  , obsOwner :: Pid
  , obsForeground :: Maybe Pid
  }

data Entry = Exact | Empty | Other Failure
  deriving (Eq)

observe :: Desktop h -> h -> Blind Observation
observe d node = do
  props <- dProps d node
  value <- case propValue props of
    NoValue -> pure NoValue
    Value raw -> Value <$> canonical d raw
    Redacted -> pure Redacted
  owner <- dOwner d node
  focused <- isFocus d node
  let Limits depth nodes = profDraftLimits (dProfile d)
  values <- if isSecure props then pure [] else do
    children <- dChildren d node
    (_, texts) <- collect owner (countInt depth) (countInt nodes) [] children
    pure (reverse texts)
  foreground <- dForeground d
  pure (Observation (props {propValue = value}) values focused owner foreground)
  where
    collect _ _ left texts [] = pure (left, texts)
    collect owner depth left texts (child : siblings)
      | depth <= 0 || left <= 0 =
          refuse DraftMismatch (FailureMessage "draft subtree exceeds the verification limit") (treeHint owner)
      | otherwise = do
          props <- dProps d child
          children <- if isSecure props then pure [] else dChildren d child
          value <- traverse (canonical d) (valueText (propValue props))
          let collected = maybe texts (: texts) value
          (remaining, nested) <- collect owner (depth - 1) (left - 1) collected children
          collect owner depth remaining nested siblings

isFocus :: Desktop h -> h -> Blind Bool
isFocus = dHasFocus

hasFocus :: Observation -> Bool
hasFocus observed = propFocused (obsProps observed) && obsIsAppFocus observed

isForeground :: Pid -> Maybe Pid -> Bool
isForeground pid = (== Just pid)

canonical :: Desktop h -> Text -> Blind Text
canonical d = dNormalize d . Text.filter (not . isBidi)
  where
    isBidi c = c `elem` ['\x061c', '\x200e', '\x200f']
      || inRange ('\x202a', '\x202e') c || inRange ('\x2066', '\x2069') c

descendantText :: Observation -> Text
descendantText = Text.intercalate "\n" . obsDescendantText

draftMatches :: Draft -> Observation -> Bool
draftMatches draft observed = case propValue (obsProps observed) of
  NoValue -> descendantsMatch
  Value own -> own == expected || Text.null own && descendantsMatch
  Redacted -> False
  where
    expected = draftText draft
    descendantsMatch = descendantText observed == expected

entry :: Maybe Draft -> Observation -> Entry
entry expected observed = case checkTarget next observed of
  Left failure -> Other failure
  Right ()
    | Just draft <- expected, draftMatches draft observed -> Exact
    | emptyDraft observed -> Empty
    | otherwise -> Other (mismatch wanted next)
  where
    wanted = maybe Empty (const Exact) expected
    next = treeHint (obsOwner observed)

expect :: Entry -> Entry -> Either Failure ()
expect _ (Other failure) = Left failure
expect wanted actual = require (actual == wanted) (mismatch wanted "blindly4 apps")

mismatch :: Entry -> Text -> Failure
mismatch wanted = Failure DraftMismatch $
  if wanted == Empty then "Target text is not empty" else "Target text differs from the draft"

emptyDraft :: Observation -> Bool
emptyDraft observed = ownEmpty && all (Text.all (== '\n')) (obsDescendantText observed)
  where ownEmpty = case propValue (obsProps observed) of
          NoValue -> True
          Value value -> Text.null value
          Redacted -> False

checkTarget :: Text -> Observation -> Either Failure ()
checkTarget next observed = do
  require (isEditable props) (Failure NotWritable "Target is not an editable text field" next)
  require (hasFocus observed) (Failure FocusUnavailable "Target is not focused" next)
  require (isForeground owner (obsForeground observed)) (notForeground owner)
  where
    props = obsProps observed
    owner = obsOwner observed

checkClick :: Pid -> Maybe Pid -> Maybe Pid -> Either Failure ()
checkClick target foreground hit = do
  require (isForeground target foreground) (notForeground target)
  require (hit == Just target) (Failure ClickOutsideTarget "Point is outside the target application" (treeHint target))

checkAction :: Action -> Maybe Text -> Props -> Either Failure ()
checkAction action expected props = do
  require (action == ActPress || action `elem` propActions props) (Failure UnsupportedAction "Element does not support this action" next)
  require (maybe True (containsCI propDescription props) expected) (Failure TargetMismatch "Element description does not match" next)
  where
    next = "blindly4 schema"
