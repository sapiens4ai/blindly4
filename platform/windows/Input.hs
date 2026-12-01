module Input (key, pointer) where

import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Char (ord, toUpper)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Foreign
import Foreign.C (withCWStringLen)
import Graphics.Win32.GDI.Types (allocaPOINT, peekPOINT)
import Graphics.Win32.Key (c_GetKeyboardLayout, c_MapVirtualKeyEx, c_VkKeyScanEx, getAsyncKeyState)
import Graphics.Win32.Misc (c_GetCursorPos, c_SetCursorPos)

import Core
import FFI

data Input = Keyboard Word16 Word16 DWord | Mouse DWord DWord

unsupported :: Text -> Failure
unsupported message = Failure UnsupportedAction message "blindly4 apps"

ready :: Blind ()
ready = do
  states <- liftIO (traverse getAsyncKeyState [0x10, 0x11, 0x12, 0x5b, 0x5c])
  ensure (all (< 0x8000) states) (unsupported "Release held modifier keys")

send :: [Input] -> Blind ()
send events = do
  let count = length events
  accepted <- liftIO $ allocaBytesAligned (40 * count) 8 $ \buffer -> do
    fillBytes buffer 0 (40 * count)
    forM_ (zip [0,40..] events) $ \(offset, event) -> do
      let ref = buffer `plusPtr` offset
      case event of
        Keyboard vk scan flags -> do
          pokeByteOff ref 0 (1 :: DWord)
          pokeByteOff ref 8 vk
          pokeByteOff ref 10 scan
          pokeByteOff ref 12 flags
        Mouse flags value -> do
          pokeByteOff ref 16 value
          pokeByteOff ref 20 flags
    sendInput (fromIntegral count) buffer 40
  ensure (accepted == fromIntegral count)
    (unsupported "SendInput accepted fewer events than requested")

stroke :: Word16 -> Word16 -> DWord -> [Input]
stroke vk scan flags = [Keyboard vk scan flags, Keyboard vk scan (flags .|. 2)]

key :: Blind DWord -> KeyEffect -> Blind ()
key focusedThread effect = do
  ready
  case effect of
    IType text -> do
      units <- liftIO $ withCWStringLen (Text.unpack (typedText text)) $ \(ptr, count) -> peekArray count ptr
      send (concatMap (\unit -> stroke 0 (fromIntegral unit) 4) units)
    IKey (KeyChord modifiers name) -> do
      vkModifiers <- traverse modifier (Set.toList modifiers)
      layout <- focusedThread >>= liftIO . c_GetKeyboardLayout
      let vk = virtualKey name
          flags = if vk `elem` (0x2e : [0x21..0x28]) then 1 else 0
      matches <- case name of
        KChar char -> liftIO ((== fromIntegral vk) <$> c_VkKeyScanEx (fromIntegral (ord char)) layout)
        KEnter -> pure True
        KEscape -> pure True
        KBackspace -> pure True
        KForwardDelete -> pure True
        KTab -> pure True
        KSpace -> pure True
        KUp -> pure True
        KDown -> pure True
        KLeft -> pure True
        KRight -> pure True
        KHome -> pure True
        KEnd -> pure True
        KPageUp -> pure True
        KPageDown -> pure True
        KFunction _ -> pure True
      ensure matches (unsupported "Switch keyboard layout")
      scanned <- liftIO (traverse (scan layout) vkModifiers)
      (code, sc) <- liftIO (scan layout vk)
      let event state (v, k) = Keyboard v k state
      send (map (event 0) scanned ++ stroke code sc flags ++ map (event 2) (reverse scanned))
  where
    scan layout vk = (,) (fromIntegral vk) . fromIntegral <$> c_MapVirtualKeyEx vk 0 layout
    modifier Cmd = orRefuse (unsupported "The Windows key is unavailable") Nothing
    modifier Ctrl = pure 0x11
    modifier Alt = pure 0x12
    modifier Shift = pure 0x10

virtualKey :: KeyName -> DWord
virtualKey = \case
  KEnter -> 0x0d
  KEscape -> 0x1b
  KBackspace -> 0x08
  KForwardDelete -> 0x2e
  KTab -> 0x09
  KSpace -> 0x20
  KUp -> 0x26
  KDown -> 0x28
  KLeft -> 0x25
  KRight -> 0x27
  KHome -> 0x24
  KEnd -> 0x23
  KPageUp -> 0x21
  KPageDown -> 0x22
  KChar char -> fromIntegral (ord (toUpper char))
  KFunction n -> 0x6f + fromIntegral n

pointer :: (Point -> Maybe (Code, Code)) -> PointerEffect -> Blind ()
pointer pixels effect = do
  ready
  let (point, motion) = case effect of
        IHover p -> (p, pure ())
        IClick p -> (p, send [Mouse 2 0, Mouse 4 0])
        IScroll p direction amount -> (p, send [wheel direction (120 * fromIntegral (countInt amount))])
  (x, y) <- orRefuse invalid (pixels point)
  arrived <- liftIO $ allocaPOINT $ \out -> do
    moved <- c_SetCursorPos x y
    found <- if moved then c_GetCursorPos out else pure False
    if found then (== (x, y)) <$> peekPOINT out else pure False
  ensure arrived invalid
  motion
  where
    invalid = unsupported "Could not move the cursor to the requested point"
    wheel ScrollUp = Mouse 0x800
    wheel ScrollDown = Mouse 0x800 . negate
    wheel ScrollLeft = Mouse 0x1000 . negate
    wheel ScrollRight = Mouse 0x1000
