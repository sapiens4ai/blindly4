module Cli.Render (renderOutput, renderFailure) where

import Data.Char (ord)
import Data.List (intersperse)
import Data.Maybe (maybeToList)
import qualified Data.Text as Text
import qualified Data.Text.Lazy as LazyText
import qualified Data.Text.Lazy.Builder as Builder
import qualified Data.Text.Lazy.Builder.Int as Builder
import Numeric (showHex)

import Cli.Parse
import Core
import Core.Run
import Core.Walk

renderOutput :: Output -> Text
renderOutput = terminate . \case
  OutSchema -> encode schemaJson
  OutPermission granted -> success [("granted", JBool granted)]
  OutApps apps -> success [("apps", JArr (map appJson apps))]
  OutTree root nodes truncated -> renderOutline (indented (length (segments root))) nodes truncated
  OutFound nodes truncated -> renderOutline renderLine nodes truncated
  OutDone address -> success (map pathField (maybeToList address))
  OutInput address outcome -> success $
    pathField address : ("verified", JBool True) : clipboardFields outcome
  where
    terminate output = if Text.null output then output else output <> "\n"
    indented depth node = Text.replicate (length (segments (nodePath node)) - depth) "  " <> renderLine node
    success fields = encode (JObj (("ok", JBool True) : fields))
    appJson app = JObj
      [ ("pid", JInt (fromIntegral (pidInt (appPid app))))
      , ("name", JStr (appName app))
      , ("active", JBool (appActive app))
      ]
    pathField address = ("path", JStr (renderPath (addrPath address)))
    clipboardFields = \case
      ClipboardUnused -> []
      ClipboardRestored -> [("clipboardRestored", JBool True)]
      ClipboardLeftForeign -> [("clipboardRestored", JBool False)]

renderFailure :: Failure -> Text
renderFailure failure = encode $ JObj
  [ ("code", JStr (slugText (failSlug failure)))
  , ("error", JStr (failError failure))
  , ("next", JStr (failNext failure))
  ]

renderLine :: Node -> Text
renderLine node = Text.unwords $ filter (not . Text.null)
  [ renderPath (nodePath node)
  , bare (roleNameText (propRole props))
  , field "" quoted (propTitle props)
  , field "desc=" quoted (propDescription props)
  , case propValue props of
      NoValue -> ""
      Value value -> field "value=" quoted (Just value)
      Redacted -> "value=<redacted>"
  , field "id=" bare (propIdentifier props)
  , group "[" "]" flags
  , group "{" "}" (map actionText (propActions props))
  , case propFrame props of
      Nothing -> ""
      Just bounds -> frame bounds
  ]
  where
    props = nodeProps node
    quoted = encode . JStr
    bare = Text.dropEnd 1 . Text.drop 1 . quoted
    field prefix format = \case
      Nothing -> ""
      Just value
        | Text.null value -> ""
        | otherwise -> prefix <> format value
    group _ _ [] = ""
    group open close items = open <> Text.intercalate "," items <> close
    flags = ["focused" | propFocused props]
         ++ ["selected" | propSelected props]
         ++ ["disabled" | not (propEnabled props)]
    frame (Rect x y width height) =
      "@" <> Text.intercalate "," (map (Text.pack . show) [x, y, width, height])

renderOutline :: (Node -> Text) -> [Node] -> Bool -> Text
renderOutline line nodes truncated = Text.intercalate "\n" (map line nodes ++ ["… truncated" | truncated])

data Json
  = JNull
  | JBool Bool
  | JInt Int
  | JStr Text
  | JArr [Json]
  | JObj [(Text, Json)]

encode :: Json -> Text
encode = LazyText.toStrict . Builder.toLazyText . render
  where
    render = \case
      JNull -> "null"
      JBool True -> "true"
      JBool False -> "false"
      JInt n -> Builder.decimal n
      JStr value -> quoted value
      JArr values -> "[" <> commaSeparated (map render values) <> "]"
      JObj fields -> "{" <> commaSeparated (map field fields) <> "}"

    field (name, value) = quoted name <> ":" <> render value
    commaSeparated = mconcat . intersperse ","
    quoted value = "\"" <> Text.foldr ((<>) . escaped) mempty value <> "\""
    escaped = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\b' -> "\\b"
      '\f' -> "\\f"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      c
        | c < '\x20' || c `elem` ['\x85', '\x2028', '\x2029'] ->
            let hex = showHex (ord c) ""
            in Builder.fromString ("\\u" <> replicate (4 - length hex) '0' <> hex)
        | otherwise -> Builder.singleton c

schemaJson :: Json
schemaJson = JObj [("commands", JArr (map commandJson commands))]
  where
    commandJson command = JObj
      [ ("name", JStr (commandNameText (cdName command)))
      , ("summary", JStr (summaryText (cdSummary command)))
      , ("risk", JStr (riskText (cdRisk command)))
      , ("options", JArr (map optionJson (commandOptions command)))
      ]
    optionJson doc = JObj
      [ ("name", JStr (optNameText (docName doc)))
      , ("arg", maybe JNull (JStr . argLabelText) (docArg doc))
      , ("required", JBool (docRequired doc))
      ]

riskText :: Risk -> Text
riskText = \case
  ReadOnly -> "read-only"
  UiMutation -> "ui-mutation"
  ExternalCommit -> "external-commit"
