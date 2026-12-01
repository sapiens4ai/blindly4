module Input where

import Control.Monad.IO.Class (liftIO)
import Data.Bits (bit, (.|.))
import qualified Data.ByteString as BS
import qualified Data.Set as Set
import qualified Data.Text.Encoding as Text
import Data.Word (Word16, Word32, Word64)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek)

import Core
import CF
import FFI

rawKey :: KeyEffect -> Blind ()
rawKey effect = do
  source <- eventSource
  case effect of
    IType value -> sendUnicode source (typedText value)
    IKey chord -> do
      (code, flags) <- keyStroke chord
      keyEvents source code >>= post flags

rawPointer :: PointerEffect -> Blind ()
rawPointer effect = do
  source <- eventSource
  case effect of
    IClick point -> traverse (mouse source point) [1, 2] >>= post 0
    IHover point -> hover source point
    IScroll point@(Point x y) direction amount -> do
      hover source point
      let n = fromIntegral (countInt amount)
          (vertical, horizontal) = case direction of
            ScrollUp -> (n, 0)
            ScrollDown -> (-n, 0)
            ScrollLeft -> (0, n)
            ScrollRight -> (0, -n)
      wheel <- created "CGEventCreateScrollWheelEvent2" (cgEventCreateScrollWheelEvent2 source 1 2 vertical horizontal 0)
      liftIO (cgEventSetLocation wheel x y)
      post 0 [wheel]

eventSource :: Blind Ref
eventSource = created "CGEventSourceCreate" (cgEventSourceCreate 1)

hover :: Ref -> Point -> Blind ()
hover source point = mouse source point 5 >>= post 0 . pure

mouse :: Ref -> Point -> Word32 -> Blind Ref
mouse source (Point x y) kind = created "CGEventCreateMouseEvent" (cgEventCreateMouseEvent source kind x y 0)

keyEvents :: Ref -> Word16 -> Blind [Ref]
keyEvents source code = traverse (created "CGEventCreateKeyboardEvent" . cgEventCreateKeyboardEvent source code) [1, 0]

post :: Word64 -> [Ref] -> Blind ()
post flags = liftIO . mapM_ (\event -> cgEventSetFlags event flags >> cgEventPost 0 event)

sendUnicode :: Ref -> Text -> Blind ()
sendUnicode source value = do
  let bytes = Text.encodeUtf16LE value
      units = BS.length bytes `quot` 2
  ensure (units <= 20) (unexpected "CGEventKeyboardSetUnicodeString")
  events <- keyEvents source 0
  liftIO $ BS.useAsCString bytes $ \buffer ->
    mapM_ (\event -> cgEventKeyboardSetUnicodeString event (fromIntegral units) (castPtr buffer)) events
  post 0 events

keyStroke :: KeyChord -> Blind (Word16, Word64)
keyStroke (KeyChord modifiers key) = do
  code <- orRefuse (unsupported (FailureMessage "Key has no macOS virtual key code")) (keyCode key)
  checkLayout (Set.member Cmd modifiers) key
  pure (code, Set.foldr ((.|.) . flag) 0 modifiers)

unsupported :: FailureMessage -> Failure
unsupported (FailureMessage message) = Failure UnsupportedAction message "blindly4 schema"

checkLayout :: Bool -> KeyName -> Blind ()
checkLayout command (KChar _) = do
  identifier <- liftIO $ do
    source <- if command then tisCopyCurrentASCIICapableKeyboardLayoutInputSource
                         else tisCopyCurrentKeyboardInputSource
    case nullable source of
      Nothing -> pure Nothing
      Just ref -> peek tisPropertyInputSourceID >>= tisGetInputSourceProperty ref >>= readString
  let supported = identifier `elem` map Just ["com.apple.keylayout.US", "com.apple.keylayout.ABC"]
  ensure supported (unsupported (FailureMessage "Switch the keyboard layout to ABC or US"))
checkLayout _ _ = pure ()

flag :: Modifier -> Word64
flag = \case
  Shift -> bit 17
  Ctrl -> bit 18
  Alt -> bit 19
  Cmd -> bit 20

keyCode :: KeyName -> Maybe Word16
keyCode = \case
  KEnter -> Just 0x24
  KEscape -> Just 0x35
  KBackspace -> Just 0x33
  KForwardDelete -> Just 0x75
  KTab -> Just 0x30
  KSpace -> Just 0x31
  KUp -> Just 0x7e
  KDown -> Just 0x7d
  KLeft -> Just 0x7b
  KRight -> Just 0x7c
  KHome -> Just 0x73
  KEnd -> Just 0x77
  KPageUp -> Just 0x74
  KPageDown -> Just 0x79
  KChar c -> lookup c ansiCodes
  KFunction n -> lookup n (zip [1 ..] functionCodes)
  where
    ansiCodes = concat
      [ zip "asdfhgzxcv" [0x00 .. 0x09], zip "bqwerty" [0x0b .. 0x11]
      , zip "123465=97-80]ou[ip" [0x12 .. 0x23]
      , zip "lj'k;\\,/nm." [0x25 .. 0x2f], [('`', 0x32)]
      ]
    functionCodes =
      [ 0x7a, 0x78, 0x63, 0x76, 0x60, 0x61, 0x62, 0x64, 0x65, 0x6d
      , 0x67, 0x6f, 0x69, 0x6b, 0x71, 0x6a, 0x40, 0x4f, 0x50, 0x5a
      ]
