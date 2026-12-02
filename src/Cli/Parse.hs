module Cli.Parse
  ( parseArgs
  , commands
  , CommandDoc (cdName, cdSummary, cdRisk)
  , commandOptions
  , OptDoc (..)
  , optNameText
  , argLabelText
  , commandNameText
  , summaryText
  , Risk (..)
  ) where

import Control.Exception (IOException, try)
import Control.Monad ((>=>))
import Control.Monad.Trans.Except (ExceptT (ExceptT), except, runExceptT, withExceptT)
import Data.Bifunctor (first)
import qualified Data.ByteString as ByteString
import Data.Char (isControl)
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8')
import Text.Read (readMaybe)

import Core

newtype OptName = OptName {optNameText :: Text}
newtype ArgLabel = ArgLabel {argLabelText :: Text}
newtype CommandName = CommandName {commandNameText :: Text}
newtype Summary = Summary {summaryText :: Text}
data Risk = ReadOnly | UiMutation | ExternalCommit

data OptDoc = OptDoc {docName :: OptName, docArg :: Maybe ArgLabel, docRequired :: Bool}

data TextSource = InlineText Text | TextFile FilePath

newtype Parser a = Parser ([OptDoc], Map Text Text -> ExceptT Text IO a)
  deriving (Functor)

instance Applicative Parser where
  pure value = Parser ([], const (pure value))
  Parser (leftDocs, parseLeft) <*> Parser (rightDocs, parseRight) =
    Parser (leftDocs ++ rightDocs, \options -> parseLeft options <*> parseRight options)

req :: OptName -> ArgLabel -> (Text -> Either Text a) -> Parser a
req name arg readValue = check required (Parser (map markRequired docs, parse))
  where
    Parser (docs, parse) = opt name arg readValue
    markRequired doc = doc {docRequired = True}
    required = maybe (Left ("Missing required option " <> optNameText name)) Right

opt :: OptName -> ArgLabel -> (Text -> Either Text a) -> Parser (Maybe a)
opt name arg readValue = Parser ([OptDoc name (Just arg) False], parse)
  where parse = except . traverse (readOption name readValue) . Map.lookup (optNameText name)

def :: OptName -> ArgLabel -> a -> (a -> Text) -> (Text -> Either Text a) -> Parser a
def name arg value display readValue =
  maybe value id <$> opt name (ArgLabel (argLabelText arg <> "=" <> display value)) readValue

flag :: OptName -> Parser Bool
flag name = Parser ([OptDoc name Nothing False], pure . Map.member (optNameText name))

check :: (a -> Either Text b) -> Parser a -> Parser b
check validate (Parser (docs, parse)) = Parser (docs, parse >=> except . validate)

readOption :: OptName -> (Text -> Either Text a) -> Text -> Either Text a
readOption name readValue = first (invalidValue name) . readValue

invalidValue :: OptName -> Text -> Text
invalidValue name message = "Invalid value for " <> optNameText name <> ": " <> message

coordinate :: Text -> Either Text Double
coordinate value = case readMaybe (Text.unpack value) of
  Just parsed | finite parsed -> Right parsed
  _ -> Left "expected a finite number"

parseRoleName :: Text -> Either Text RoleName
parseRoleName value = do
  name <- mkRoleName value
  if roleNameText name == value
    then Right name
    else Left "Use the lowercase role name from the outline without an AX prefix"

parseText :: (Char -> Bool) -> Text -> Either Text Text
parseText invalid value
  | Text.any invalid value = Left "Text contains a disallowed control character"
  | otherwise = Right value

data CommandDoc = CommandDoc
  { cdName :: CommandName, cdSummary :: Summary, cdRisk :: Risk, cdParser :: Parser Command }

commands :: [CommandDoc]
commands = setupAndObservation ++ actionCommands

commandOptions :: CommandDoc -> [OptDoc]
commandOptions command = docs
  where Parser (docs, _) = cdParser command

setupAndObservation :: [CommandDoc]
setupAndObservation =
  [ CommandDoc (CommandName "schema") (Summary "List commands and options") ReadOnly (pure Schema)
  , CommandDoc (CommandName "request-permission") (Summary "Request accessibility permission") UiMutation (pure RequestPermission)
  , CommandDoc (CommandName "apps") (Summary "List running applications") ReadOnly (pure Apps)
  , guardedCommand (CommandName "activate") (Summary "Activate an application") UiMutation
      (Activate <$> pid)
  , guardedCommand (CommandName "tree") (Summary "Show the accessibility tree") ReadOnly
      (Tree <$> targetPid <*> opt (OptName "--path") (ArgLabel "P") parsePath <*> limits)
  , guardedCommand (CommandName "find") (Summary "Find accessibility elements in an application") ReadOnly
      (Find <$> targetPid <*> query)
  ]

actionCommands :: [CommandDoc]
actionCommands =
  [ guardedCommand (CommandName "press") (Summary "Press an accessibility element") ExternalCommit
      (Press <$> address <*> pressGuards)
  , guardedCommand (CommandName "focus") (Summary "Focus an accessibility element") UiMutation
      (Focus <$> address)
  , guardedCommand (CommandName "show-menu") (Summary "Show an element's menu") UiMutation
      (ShowMenu <$> address)
  , guardedCommand (CommandName "scroll-to") (Summary "Scroll an element into view") UiMutation
      (ScrollTo <$> address)
  , guardedCommand (CommandName "input") (Summary "Enter and verify text in an element") UiMutation
      (Input <$> address <*> text inputText)
  , guardedCommand (CommandName "type") (Summary "Type text into an application") UiMutation
      (Type <$> pid <*> text mkTyped)
  , guardedCommand (CommandName "key") (Summary "Send a key chord to an application") ExternalCommit
      (Key <$> pid <*> req (OptName "--key") (ArgLabel "K") parseKeyChord
        <*> draftCheck (OptName "--target-path"))
  , guardedCommand (CommandName "click") (Summary "Click a point in an application") UiMutation
      (Click <$> pid <*> point)
  , guardedCommand (CommandName "hover") (Summary "Hover over an element") UiMutation
      (Hover <$> address)
  , guardedCommand (CommandName "scroll") (Summary "Scroll in an application") UiMutation
      (Scroll <$> address <*> req (OptName "--direction") (ArgLabel directionChoices) direction
        <*> number (OptName "--amount") amountBound amountDefault)
  ]
  where
    point = Point <$> req (OptName "--x") (ArgLabel "X") coordinate
      <*> req (OptName "--y") (ArgLabel "Y") coordinate
    pressGuards = PressGuards <$> opt (OptName "--expect-description") (ArgLabel "T") Right
      <*> draftCheck (OptName "--require-value-path")
    inputText = parseText (\c -> isControl c && c /= '\n') . Text.replace "\r" "\n" . Text.replace "\r\n" "\n"

guardedCommand :: CommandName -> Summary -> Risk -> Parser AppCommand -> CommandDoc
guardedCommand name summary risk = CommandDoc name summary risk . fmap Guarded

pid :: Parser Pid
pid = req (OptName "--pid") (ArgLabel "PID") pidValue

targetPid :: Parser Target
targetPid = maybe Foreground TargetPid <$> opt (OptName "--pid") (ArgLabel "PID") pidValue

pidValue :: Text -> Either Text Pid
pidValue = decimal >=> mkPid

address :: Parser Address
address = Address <$> pid <*> req (OptName "--path") (ArgLabel "P") parsePath

limits :: Parser Limits
limits = Limits <$> depth treeDepthDefault
  <*> number (OptName "--max-nodes") nodeBudgetBound nodeBudgetDefault

query :: Parser Query
query = Query <$> opt (OptName "--title") (ArgLabel "T") Right
  <*> opt (OptName "--role") (ArgLabel "R") parseRoleName
  <*> opt (OptName "--value") (ArgLabel "V") Right
  <*> opt (OptName "--description") (ArgLabel "D") Right
  <*> opt (OptName "--identifier") (ArgLabel "ID") Right
  <*> opt (OptName "--under") (ArgLabel "P") parsePath
  <*> flag (OptName "--focused") <*> depth findDepthDefault
  <*> number (OptName "--limit") limitBound limitDefault

draftCheck :: OptName -> Parser (Maybe DraftCheck)
draftCheck name = check paired ((,) <$> opt name (ArgLabel "P") parsePath <*> textOption valueName (ArgLabel "T") mkDraft)
  where
    valueName = OptName "--require-value"
    paired (Nothing, Nothing) = Right Nothing
    paired (Just target, Just value) = Right (Just (DraftCheck target value))
    paired _ = Left ("Supply " <> optNameText name <> " and " <> optNameText valueName <> " together")

depth :: Count -> Parser Count
depth = number (OptName "--depth") depthBound

number :: OptName -> Bound -> Count -> Parser Count
number name bounds value = def name (ArgLabel "N") value (Text.pack . show . countInt) (decimal >=> mkCount bounds)

text :: (Text -> Either Text a) -> Parser a
text = check (maybe (Left "Supply --text or --text-file") Right) . textOption (OptName "--text") (ArgLabel "T")

textOption :: OptName -> ArgLabel -> (Text -> Either Text a) -> Parser (Maybe a)
textOption inline label validate = Parser (docs, parse >=> traverse resolve)
  where
    file = OptName (optNameText inline <> "-file")
    Parser (docs, parse) = check atMostOne
      ((,) <$> opt inline label (Right . InlineText) <*> opt file (ArgLabel "F") (Right . TextFile . Text.unpack))
    atMostOne = \case
      (Just _, Just _) -> Left ("Supply only one of " <> optNameText inline <> " or " <> optNameText file)
      (Just source, Nothing) -> Right (Just source)
      (Nothing, source) -> Right source
    resolve = \case
      InlineText value -> except (readOption inline validate value)
      TextFile path -> withExceptT (invalidValue file) (readTextFile path >>= except . validate)

readTextFile :: FilePath -> ExceptT Text IO Text
readTextFile path = ExceptT (utf8Text <$> try (ByteString.readFile path))
  where
    utf8Text :: Either IOException ByteString.ByteString -> Either Text Text
    utf8Text = first (const "could not read the file") >=> first (const "expected UTF-8 text") . decodeUtf8'

direction :: Text -> Either Text ScrollDir
direction name = maybe (Left ("expected one of " <> directionChoices)) Right
  (find ((== name) . directionText) [minBound .. maxBound])

directionChoices :: Text
directionChoices = Text.intercalate "|" (map directionText [minBound .. maxBound])

directionText :: ScrollDir -> Text
directionText = \case
  ScrollUp -> "up"
  ScrollDown -> "down"
  ScrollLeft -> "left"
  ScrollRight -> "right"

parseArgs :: [Text] -> IO (Either Failure Command)
parseArgs = \case
  [] -> commandHelp "A command is required"
  "--help" : _ -> commandHelp "Choose a command"
  name : args -> maybe (commandHelp ("Unknown command " <> name)) (parseCommand name args . cdParser)
    (find ((== name) . commandNameText . cdName) commands)
  where
    commandHelp message = pure (Left (Failure UsageError message "blindly4 schema"))
    parseCommand name args (Parser (docs, parse)) =
      first (\message -> Failure UsageError message (usage name docs))
        <$> runExceptT (except (collect docs Map.empty args) >>= parse)
    collect _ options [] = Right options
    collect _ _ ("--help" : _) = Left "Specify the command options below"
    collect docs options (name : rest) = case find ((== name) . optNameText . docName) docs of
      Nothing -> Left ("Unknown option " <> name)
      Just doc
        | Map.member name options -> Left ("Duplicate option " <> name)
        | otherwise -> case (docArg doc, rest) of
            (Nothing, _) -> collect docs (Map.insert name name options) rest
            (Just _, value : remaining) -> collect docs (Map.insert name value options) remaining
            (Just _, []) -> Left ("Missing value for " <> name)
    usage name docs = Text.unwords ("blindly4" : name : map optionUsage docs)
    optionUsage doc
      | docRequired doc = syntax
      | otherwise = "[" <> syntax <> "]"
      where
        name = optNameText (docName doc)
        syntax = maybe name (\arg -> name <> " " <> argLabelText arg) (docArg doc)
