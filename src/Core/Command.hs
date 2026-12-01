module Core.Command where

import Data.Char (isAsciiLower, isDigit)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text

import Core.Types

data Target = Foreground | TargetPid Pid

data Limits = Limits {limDepth :: Count, limNodes :: Count}

data Query = Query
  { qTitle :: Maybe Text
  , qRole :: Maybe RoleName
  , qValue :: Maybe Text
  , qDescription :: Maybe Text
  , qIdentifier :: Maybe Text
  , qUnder :: Maybe Path
  , qFocused :: Bool
  , qDepth :: Count
  , qLimit :: Count
  }

data DraftCheck = DraftCheck Path Draft

data PressGuards = PressGuards
  { pgExpectDescription :: Maybe Text
  , pgRequireDraft :: Maybe DraftCheck
  }

data Command = Schema | RequestPermission | Apps | Guarded AppCommand

data AppCommand
  = Activate Pid
  | Tree Target (Maybe Path) Limits
  | Find Target Query
  | Press Address PressGuards
  | Focus Address
  | ShowMenu Address
  | ScrollTo Address
  | Input Address Text
  | Type Pid Typed
  | Key Pid KeyChord (Maybe DraftCheck)
  | Click Pid Point
  | Hover Address
  | Scroll Address ScrollDir Count

data Modifier = Cmd | Ctrl | Alt | Shift
  deriving (Eq, Ord)

data KeyName
  = KEnter | KEscape | KBackspace | KForwardDelete | KTab | KSpace
  | KUp | KDown | KLeft | KRight | KHome | KEnd | KPageUp | KPageDown
  | KChar Char
  | KFunction Int

data KeyChord = KeyChord (Set Modifier) KeyName

parseKeyChord :: Text -> Either Text KeyChord
parseKeyChord text =
  case reverse (Text.splitOn "+" (Text.toLower text)) of
    key : reversedModifiers ->
      KeyChord
        <$> (Set.fromList <$> traverse parseModifier (reverse reversedModifiers))
        <*> parseKey key
    [] -> Left "Key chord must contain a key"
  where
    parseModifier name = maybe (Left ("Unsupported modifier: " <> name)) Right (lookup name modifiers)
    parseKey "" = Left "Key chord must end with a key"
    parseKey name = case Text.unpack name of
      [c] | isAsciiLower c || isDigit c -> Right (KChar c)
      _ -> maybe (Left ("Unsupported key: " <> name)) Right (lookup name namedKeys)
    modifiers =
      [ ("cmd", Cmd), ("command", Cmd)
      , ("ctrl", Ctrl), ("control", Ctrl)
      , ("alt", Alt), ("option", Alt)
      , ("shift", Shift)
      ]
    namedKeys =
      [ ("enter", KEnter), ("return", KEnter)
      , ("escape", KEscape), ("esc", KEscape)
      , ("backspace", KBackspace), ("delete", KBackspace)
      , ("forward-delete", KForwardDelete)
      , ("tab", KTab), ("space", KSpace)
      , ("up", KUp), ("down", KDown), ("left", KLeft), ("right", KRight)
      , ("home", KHome), ("end", KEnd), ("pageup", KPageUp), ("pagedown", KPageDown)
      ]
      ++ [(Text.pack ('f' : show n), KFunction n) | n <- [1 .. 24]]
