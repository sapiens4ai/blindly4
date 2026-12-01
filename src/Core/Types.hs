module Core.Types
  ( Pid
  , mkPid
  , validPid
  , valid
  , pidInt
  , Point (..)
  , Rect (..)
  , RoleKind (..)
  , RoleName
  , mkRoleName
  , roleNameText
  , Action (..)
  , actionText
  , ElementValue (..)
  , valueText
  , containsCI
  , Props (..)
  , AppInfo (..)
  , ScrollDir (..)
  , isSecure
  , isEditable
  , centerOf
  , finite
  , Count
  , Bound
  , mkCount
  , countInt
  , depthMax
  , nodeBudgetMax
  , depthBound
  , nodeBudgetBound
  , limitBound
  , amountBound
  , treeDepthDefault
  , findDepthDefault
  , nodeBudgetDefault
  , limitDefault
  , amountDefault
  , decimal
  , Draft
  , mkDraft
  , draftText
  , Typed
  , mkTyped
  , typedText
  , typedChunks
  , Path
  , Address (..)
  , rootPath
  , parsePath
  , renderPath
  , childPath
  , segments
  ) where

import Control.Monad (guard)
import Data.Char (isControl, isDigit)
import Data.Int (Int32)
import Data.Ix (inRange)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Read as TextRead

newtype Pid = Pid Int32
  deriving (Eq)

mkPid :: Int32 -> Either Text Pid
mkPid n
  | n > 0 = Right (Pid n)
  | otherwise = Left "PID must be positive"

validPid :: Int32 -> Maybe Pid
validPid = valid . mkPid

valid :: Either e a -> Maybe a
valid = either (const Nothing) Just

pidInt :: Pid -> Int32
pidInt (Pid n) = n

data Point = Point !Double !Double

data Rect = Rect !Double !Double !Double !Double

data RoleKind = TextInput | OtherKind
  deriving (Eq)

newtype RoleName = RoleName Text
  deriving (Eq)

mkRoleName :: Text -> Either Text RoleName
mkRoleName rawName
  | Text.null name = Left "Role name must be nonempty"
  | otherwise = Right (RoleName name)
  where
    name = Text.toLower (maybe rawName id (Text.stripPrefix "AX" rawName))

roleNameText :: RoleName -> Text
roleNameText (RoleName name) = name

data Action = ActPress | ActShowMenu | ActScrollTo
  deriving (Eq, Enum, Bounded)

actionText :: Action -> Text
actionText = \case
  ActPress -> "press"
  ActShowMenu -> "show-menu"
  ActScrollTo -> "scroll-to"

data ElementValue = NoValue | Value Text | Redacted
  deriving (Eq)

valueText :: ElementValue -> Maybe Text
valueText = \case
  NoValue -> Nothing
  Value value -> Just value
  Redacted -> Nothing

data Props = Props
  { propKind :: RoleKind
  , propRole :: RoleName
  , propTitle :: Maybe Text
  , propDescription :: Maybe Text
  , propIdentifier :: Maybe Text
  , propValue :: ElementValue
  , propEnabled :: Bool
  , propFocused :: Bool
  , propSelected :: Bool
  , propSettable :: Bool
  , propFrame :: Maybe Rect
  , propActions :: [Action]
  }

containsCI :: (Props -> Maybe Text) -> Props -> Text -> Bool
containsCI field props needle =
  maybe False (Text.isInfixOf (Text.toCaseFold needle) . Text.toCaseFold) (field props)

data AppInfo = AppInfo {appPid :: Pid, appName :: Text, appActive :: Bool}

data ScrollDir = ScrollUp | ScrollDown | ScrollLeft | ScrollRight
  deriving (Enum, Bounded)

isSecure :: Props -> Bool
isSecure p = propValue p == Redacted

isEditable :: Props -> Bool
isEditable props =
  propKind props == TextInput
    && propEnabled props
    && not (isSecure props)

centerOf :: Props -> Maybe Point
centerOf props = do
  Rect x y width height <- propFrame props
  let centerX = x + width / 2
      centerY = y + height / 2
  guard (width > 0 && height > 0 && all finite [centerX, centerY])
  pure (Point centerX centerY)

finite :: Double -> Bool
finite n = not (isNaN n || isInfinite n)

newtype Count = Count Int

data Bound = Bound Text Int Int

depthMax, nodeBudgetMax :: Int
depthMax = 64
nodeBudgetMax = 10000

depthBound, nodeBudgetBound, limitBound, amountBound :: Bound
depthBound = Bound "Depth" 0 depthMax
nodeBudgetBound = Bound "Node budget" 1 nodeBudgetMax
limitBound = Bound "Limit" 1 10000
amountBound = Bound "Amount" 1 100

treeDepthDefault, findDepthDefault, nodeBudgetDefault, limitDefault, amountDefault :: Count
treeDepthDefault = Count 4
findDepthDefault = Count 8
nodeBudgetDefault = Count 250
limitDefault = Count 25
amountDefault = Count 3

countInt :: Count -> Int
countInt (Count n) = n

mkCount :: Bound -> Int -> Either Text Count
mkCount (Bound name lo hi) n
  | inRange (lo, hi) n = Right (Count n)
  | otherwise = Left (name <> " must be between " <> display lo <> " and " <> display hi)
  where display = Text.pack . show

decimal :: Integral a => Text -> Either Text a
decimal value = case TextRead.signed readDigits value of
  Right (parsed, rest)
    | Text.null rest
    , let bounded = fromInteger parsed
    , toInteger bounded == parsed -> Right bounded
  _ -> Left "expected an integer in range"
  where
    readDigits digits
      | Text.null significant && not (Text.null digits) = Right (0, "")
      | Text.compareLength significant 20 == GT = Left "integer has too many digits"
      | otherwise = TextRead.decimal significant
      where significant = Text.dropWhile (== '0') digits

newtype Draft = Draft Text

draftText :: Draft -> Text
draftText (Draft text) = text

mkDraft :: Text -> Either Text Draft
mkDraft text
  | Text.null text = Left "Draft must be nonempty"
  | otherwise = Right (Draft text)

newtype Typed = Typed Text

typedText :: Typed -> Text
typedText (Typed text) = text

mkTyped :: Text -> Either Text Typed
mkTyped text
  | Text.any isControl text = Left "Text contains a disallowed control character"
  | otherwise = Right (Typed text)

typedChunks :: Typed -> [Typed]
typedChunks = map Typed . Text.chunksOf 10 . typedText

newtype Path = Path [Int]
  deriving (Eq)

data Address = Address {addrPid :: Pid, addrPath :: Path}

rootPath :: Path
rootPath = Path []

pathTooDeep, invalidChildIndex :: Text
pathTooDeep = "Path must have at most " <> Text.pack (show depthMax) <> " segments"
invalidChildIndex = "Path segments must be nonnegative decimal child indices"

parsePath :: Text -> Either Text Path
parsePath text
  | Text.null text = Right rootPath
  | otherwise = case splitAt depthMax (Text.splitOn "." text) of
      (parts, []) -> Path <$> traverse parseIndex parts
      _ -> Left pathTooDeep
  where
    parseIndex part
      | Text.null digits = Left invalidChildIndex
      | otherwise = case decimal digits of
          Left _ -> Left "Path index is too large"
          Right index | Text.null rest -> Right index
          Right _ -> Left invalidChildIndex
      where (digits, rest) = Text.span isDigit part

renderPath :: Path -> Text
renderPath (Path indices) = Text.intercalate "." (map (Text.pack . show) indices)

childPath :: Path -> Int -> Either Text Path
childPath (Path ixs) i
  | length ixs >= depthMax = Left pathTooDeep
  | i < 0 = Left invalidChildIndex
  | otherwise = Right (Path (ixs ++ [i]))

segments :: Path -> [Int]
segments (Path ixs) = ixs
