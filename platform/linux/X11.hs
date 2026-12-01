module X11
  ( X11, withX11, foreground, pidAt, activate, settled, key, pointer ) where

import Control.Exception (mask, onException)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Data.Char (ord, toUpper)
import Data.List (nub)
import Data.Maybe (isJust, isNothing, listToMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Foreign hiding (void)
import Foreign.C

import Core
import FFI

data X11 = X11 {display :: Ref, root :: Window}

stale, unsupported :: Failure
stale = Failure StalePath "X11 window is unavailable" "blindly4 apps"
unsupported = Failure UnsupportedAction "X11 input is unavailable" "blindly4 apps"

withX11 :: (X11 -> Blind a) -> Blind a
withX11 action = do
  d <- liftIO (xOpen nullPtr)
  ensure (d /= nullPtr) (denied "Cannot open the X11 display")
  present <- liftIO $ do
    handler <- errorHandler (\_ _ -> pure 0)
    _ <- xSetErrorHandler handler
    alloca $ \out -> xTestPresent d out out out out
  ensure (present /= 0) (denied "XTest is unavailable")
  liftIO (X11 d <$> xRoot d) >>= action
  where
    denied message = Failure PermissionDenied message "Start an X11 session"

signature :: [Keysym] -> Maybe Keysym
signature (sym : rest)
  | sym >= unicodeKeysym && all (== 0) (dropWhile (== sym) rest) = Just sym
signature _ = Nothing

windowResult :: IO (Maybe a) -> Blind a
windowResult query = liftIO query >>= orRefuse stale

readResult :: Bool -> IO a -> IO (Maybe a)
readResult ok result = if ok then Just <$> result else pure Nothing

internAtom :: X11 -> String -> IO Atom
internAtom x name = withCString name $ \str -> xAtom (display x) str 0

prop :: X11 -> Window -> String -> Atom -> Blind [CULong]
prop x win name expected = windowResult $ alloca $ \fmt -> alloca $ \buf -> allocaArray 3 $ \out -> do
  atom <- internAtom x name
  poke buf nullPtr
  let count = advancePtr out 1
      remaining = advancePtr out 2
      propertyType = if expected == 0 then atom else expected
  status <- xProperty (display x) win atom 0 (fromIntegral nodeBudgetMax) 0 propertyType
    out fmt count remaining buf
  readResult (status == 0) $ do
    ptr <- peek buf
    format <- peek fmt
    after <- peek remaining
    n <- fromIntegral <$> peek count
    let complete = after == 0 && ptr /= nullPtr
    if complete && format == 32 then peekArray n ptr else pure []

windowPid :: X11 -> Window -> Blind (Maybe Pid)
windowPid x win = do
  ids <- prop x win "_NET_WM_PID" cardinalAtom
  pure (listToMaybe ids >>= validPid . fromIntegral)
  where cardinalAtom = 6

tree :: X11 -> Window -> Blind (Window, [Window])
tree x win = windowResult $ allocaArray 2 $ \windows -> alloca $ \buf -> alloca $ \count -> do
  let parent = advancePtr windows 1
  status <- xTree (display x) win windows parent buf count
  readResult (status /= 0) $ do
    ptr <- peek buf
    n <- min (fromIntegral nodeBudgetMax) <$> peek count
    (,) <$> peek parent <*> peekArray (fromIntegral n) ptr

clientPid :: X11 -> Window -> Blind (Maybe Pid)
clientPid _ 0 = pure Nothing
clientPid x win = do
  direct <- windowPid x win
  case direct of
    Just pid -> pure (Just pid)
    Nothing -> tree x win >>= walk nodeBudgetMax descendant . snd
  where
    descendant child = do
      state <- prop x child "WM_STATE" 0
      if null state then Left . snd <$> tree x child else Right <$> windowPid x child

walk :: Int -> (Window -> Blind (Either [Window] (Maybe a))) -> [Window] -> Blind (Maybe a)
walk 0 _ _ = pure Nothing
walk _ _ [] = pure Nothing
walk remaining visit (win : rest) = visit win >>= \case
  Right found -> pure found
  Left next -> walk (remaining - 1) visit (next ++ rest)

activeWindowName :: String
activeWindowName = "_NET_ACTIVE_WINDOW"

foreground :: X11 -> Blind (Maybe Pid)
foreground x = do
  wins <- prop x r activeWindowName windowAtom
  case wins of
    win : _ | win /= 0 -> do
      active <- windowPid x win
      focused <- liftIO $ alloca $ \out -> alloca $ \revert -> xFocus d out revert >> peek out
      top <- walk depthMax ancestor [focused]
      owner <- maybe (pure Nothing) (clientPid x) top
      let sameApp = isJust active && active == owner
      available <- if sameApp then liftIO probe else pure False
      pure (if available then active else Nothing)
    _ -> pure Nothing
  where
    d = display x
    r = root x
    probe = do
      status <- xGrabKeyboard d r 0 grabAsync grabAsync 0
      if status /= 0 then pure False else do
        _ <- xUngrabKeyboard d 0
        True <$ xSync d 0
    ancestor win
      | win <= 1 || win == r = pure (Right Nothing)
      | otherwise = do
          (parent, _) <- tree x win
          pure (if parent == r then Right (Just win) else Left [parent])

pointCoords :: Point -> Maybe (CInt, CInt)
pointCoords (Point x y) =
  if all (\n -> n >= 0 && n <= 32767) [x, y] then Just (round x, round y) else Nothing

pidAt :: X11 -> Point -> Blind (Maybe Pid)
pidAt x point = maybe (pure Nothing) locate (pointCoords point)
  where
    r = root x
    locate (px, py) = do
      hit <- windowResult $ allocaArray 2 $ \coords -> alloca $ \child -> do
        status <- xTranslate (display x) r r px py coords (advancePtr coords 1) child
        readResult (status /= 0) (peek child)
      clientPid x hit

activate :: X11 -> Pid -> Blind ()
activate x pid = do
  wins <- prop x (root x) "_NET_CLIENT_LIST_STACKING" windowAtom
  target <- walk nodeBudgetMax owned (reverse wins) >>= orRefuse stale
  sent <- sync x (send target)
  ensure (sent /= 0) stale
  where
    owned win = do
      owner <- windowPid x win
      pure (if owner == Just pid then Right (Just win) else Left [])
    send win = do
      atom <- internAtom x activeWindowName
      let d = display x
          message = [0, 0, 0, fromIntegral (ptrToIntPtr d), fromIntegral win, fromIntegral atom, 0, pagerSource]
      withArray (message ++ replicate (xEventWords - length message) 0) $ \event -> do
        poke (castPtr event) clientMessage
        poke (castPtr (advancePtr event formatOffset)) (32 :: CInt)
        xSendEvent d (root x) 0 substructureMask (castPtr event)
    clientMessage = 33 :: CInt
    formatOffset = 6
    pagerSource = 2 :: CLong
    xEventWords = 24
    substructureMask = 0x180000

sync :: X11 -> IO a -> Blind a
sync x action = liftIO (action <* xSync (display x) 0)

keymap :: Ref -> Blind (Int, [(Keycode, [Keysym])])
keymap d = windowResult $ allocaArray 2 $ \range -> alloca $ \width -> do
  let high = advancePtr range 1
  _ <- xKeycodeRange d range high
  first <- peek range
  lastCode <- peek high
  let codes = [first .. lastCode]
  rows <- xReadMap d (fromIntegral first) (fromIntegral (length codes)) width
  if rows == nullPtr then pure Nothing else do
    n <- fromIntegral <$> peek width
    readResult (n > 0) $ (n,) <$> sequence
      [(fromIntegral code,) <$> peekArray n (advancePtr rows (i * n)) | (i, code) <- zip [0 ..] codes]

writeKey :: Ref -> Int -> Keysym -> Keycode -> IO ()
writeKey d width sym code = withArray (replicate width sym) $ \ptr ->
  void (xWriteMap d (fromIntegral code) (fromIntegral width) ptr 1)

settled :: X11 -> Blind ()
settled x = do
  let d = display x
  (width, rows) <- keymap d
  sync x $ mapM_ (writeKey d width 0) [code | (code, row) <- rows, isJust (signature row)]

key :: X11 -> KeyEffect -> Blind ()
key x (IType typed) = typeText x typed
key x (IKey chord) = chordKey x chord

typeText :: X11 -> Typed -> Blind ()
typeText x typed = do
  (group, _, _) <- keyboardState x
  (width, rows) <- keymap d
  layout <- liftIO (textLayout d group rows)
  let chars = map (fromIntegral . ord) (Text.unpack (typedText typed))
      planned = [(sym, layoutKey layout sym) | sym <- chars]
      current = [(sym, code) | (code, row) <- rows, Just sym <- [signature row]]
      required = nub [unicodeKeysym + sym | (sym, Nothing) <- planned]
      missing = filter (isNothing . flip lookup current) required
      freeCodes = [code | (code, row) <- rows, all (== 0) row]
      reusable = [code | (sym, code) <- current, sym `notElem` required]
      fresh = zip missing (freeCodes ++ reusable)
      stroke (_, Just bound) = Just bound
      stroke (sym, Nothing) = (, Nothing) <$> lookup (unicodeKeysym + sym) (current ++ fresh)
  ensure (length fresh == length missing)
    (Failure UnsupportedAction "Too many distinct characters for X11 typing" "Use blindly4 input")
  keys <- traverse (orRefuse unsupported . stroke) planned
  sync x (mapM_ (uncurry (writeKey d width)) fresh)
  let send = sendAll (pressTextKey x) keys
      lock = xLockModifiers d coreKeyboard lockMask
  (_, locked) <- typingState x
  sendInput x (if locked == 0 then send else whileHeld lock 0 locked send)
  where d = display x

textLayout :: Ref -> CInt -> [(Keycode, [Keysym])] -> IO [(Keysym, (Keycode, Maybe Keycode))]
textLayout d group rows = do
  shiftCode <- xKeycode d 0xffe1
  concat <$> traverse (levels shiftCode) [entry | entry@(_, row) <- rows, isNothing (signature row)]
  where
    symbols code index = traverse (xKeysym d code index) [0, 1]
    levels shiftCode (code, row) = do
      active <- symbols code group
      selected <- if group /= 0 && all (== 0) active then singleGroup code row else pure active
      pure (zip selected ((code, Nothing) : [(code, Just shiftCode) | shiftCode /= 0]))
    singleGroup code row
      | take 2 row == take 2 (drop 2 row) = do
          second <- symbols code 1
          if all (== 0) second then symbols code 0 else pure []
      | otherwise = pure []

layoutKey :: [(Keysym, (Keycode, Maybe Keycode))] -> Keysym -> Maybe (Keycode, Maybe Keycode)
layoutKey layout sym = listToMaybe [keyStroke | (signal, keyStroke) <- layout, matches signal]
  where
    matches signal = signal == unicodeKeysym + sym || (nativeValue && signal == sym)
    nativeValue = sym <= 0xff || sym == 0x20ac

pressTextKey :: X11 -> (Keycode, Maybe Keycode) -> IO Bool
pressTextKey x (code, held) =
  let press = tap (keyEvent x code)
  in maybe press (\shiftKey -> whileHeld (keyEvent x shiftKey) 1 0 press) held

typingState :: X11 -> Blind (CInt, CUInt)
typingState x = do
  (group, active, locked) <- keyboardState x
  ensure (active .&. typingModifiers == 0)
    (Failure UnsupportedAction "Release modifier keys before typing" "Release Shift, Control, Alt, and Super")
  pure (group, locked)
  where typingModifiers = 0xed

keyboardState :: X11 -> Blind (CInt, CUInt, CUInt)
keyboardState x = do
  state <- liftIO $ allocaBytesAligned 18 2 $ \out -> do
    status <- xKeyboardState (display x) coreKeyboard out
    let byte offset = fromIntegral <$> (peekByteOff out offset :: IO CUChar)
    readResult (status == 0) $ (,,) <$> byte 0 <*> byte 6 <*> ((.&. lockMask) <$> byte 9)
  orRefuse unsupported state

chordKey :: X11 -> KeyChord -> Blind ()
chordKey x (KeyChord modifiers name) = do
  modifierCodes <- traverse modifierCode (Set.toList modifiers)
  code <- case name of
    KChar c -> charCode c
    other -> named unsupported (keysym other)
  sendInput x (foldr holdModifier (tap (keyEvent x code)) modifierCodes)
  where
    d = display x
    holdModifier code = whileHeld (keyEvent x code) 1 0
    modifierCode modKey = orRefuse unsupported (modifier modKey) >>= named unsupported
    shifted = Set.member Shift modifiers
    latin = Set.member Ctrl modifiers || Set.member Alt modifiers
    named failure sym = do
      code <- liftIO (xKeycode d sym)
      code <$ ensure (code /= 0) failure
    charCode c = do
      let sym = fromIntegral (ord c)
          noLatin = Failure UnsupportedAction "No Latin key for this chord" "Add a Latin keyboard layout"
      code <- named noLatin sym
      if latin then do
        variants <- liftIO $ sequence [xKeysym d code group level | group <- [0 .. 3], level <- [0, 1]]
        code <$ ensure (sym `elem` variants) noLatin
      else do
        (group, _, _) <- keyboardState x
        actual <- liftIO (xKeysym d code group (if shifted then 1 else 0))
        code <$ ensure (actual == fromIntegral (ord (if shifted then toUpper c else c)))
          (Failure UnsupportedAction "Key is unavailable in the active XKB group" "Switch keyboard layout")

modifier :: Modifier -> Maybe Keysym
modifier = \case
  Cmd -> Nothing
  Ctrl -> Just 0xffe3
  Alt -> Just 0xffe9
  Shift -> Just 0xffe1

keysym :: KeyName -> Keysym
keysym = \case
  KEnter -> 0xff0d
  KEscape -> 0xff1b
  KBackspace -> 0xff08
  KForwardDelete -> 0xffff
  KTab -> 0xff09
  KSpace -> 0x20
  KUp -> 0xff52
  KDown -> 0xff54
  KLeft -> 0xff51
  KRight -> 0xff53
  KHome -> 0xff50
  KEnd -> 0xff57
  KPageUp -> 0xff55
  KPageDown -> 0xff56
  KChar c -> fromIntegral (ord c)
  KFunction n -> 0xffbd + fromIntegral n

keyEvent :: X11 -> Keycode -> CInt -> IO CInt
keyEvent x code down = xTestKey (display x) (fromIntegral code) down 0

whileHeld :: (a -> IO CInt) -> a -> a -> IO Bool -> IO Bool
whileHeld event down up action = mask $ \restore -> do
  sent <- event down
  ok <- restore (if sent == 0 then pure False else action) `onException` void (event up)
  released <- event up
  pure (ok && released /= 0)

tap :: (CInt -> IO CInt) -> IO Bool
tap event = whileHeld event 1 0 (pure True)

sendInput :: X11 -> IO Bool -> Blind ()
sendInput x send = sync x send >>= flip ensure unsupported

sendAll :: (a -> IO Bool) -> [a] -> IO Bool
sendAll send = foldr step (pure True)
  where step item rest = send item >>= \ok -> if ok then rest else pure False

pointer :: X11 -> PointerEffect -> Blind ()
pointer x effect = case effect of
  IHover p -> route p []
  IClick p -> route p [1]
  IScroll p dir count -> route p (replicate (countInt count) (button dir))
  where
    d = display x
    route point buttons = do
      (px, py) <- orRefuse unsupported (pointCoords point)
      sendInput x $ do
        screen <- xScreen d
        moved <- xTestMotion d screen px py 0
        if moved == 0 then pure False else sendAll click buttons
    click code = tap (\down -> xTestButton d code down 0)
    button = \case
      ScrollUp -> 4
      ScrollDown -> 5
      ScrollLeft -> 6
      ScrollRight -> 7
