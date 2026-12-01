module FFI where

import Foreign
import Foreign.C

type Ref = Ptr ()
type ErrorOut = Ptr Ref
type Window = CULong
type Atom = CULong
type Keycode = CUChar
type Keysym = CULong

foreign import ccall "atspi_init"
  atspiInit :: IO CInt
foreign import ccall "atspi_set_timeout"
  atspiSetTimeout :: CInt -> CInt -> IO ()
foreign import ccall "atspi_get_desktop"
  atspiDesktop :: CInt -> IO Ref
foreign import ccall "atspi_accessible_clear_cache"
  atspiClearCache :: Ref -> IO ()
foreign import ccall "atspi_accessible_get_child_count"
  atspiCount :: Ref -> ErrorOut -> IO CInt
foreign import ccall "atspi_accessible_get_child_at_index"
  atspiChild :: Ref -> CInt -> ErrorOut -> IO Ref
foreign import ccall "atspi_accessible_get_parent"
  atspiParent :: Ref -> ErrorOut -> IO Ref
foreign import ccall "atspi_accessible_get_role"
  atspiRole :: Ref -> ErrorOut -> IO CInt
foreign import ccall "atspi_accessible_get_role_name"
  atspiRoleName :: Ref -> ErrorOut -> IO CString
foreign import ccall "atspi_accessible_get_name"
  atspiName :: Ref -> ErrorOut -> IO CString
foreign import ccall "atspi_accessible_get_description"
  atspiDescription :: Ref -> ErrorOut -> IO CString
foreign import ccall "atspi_accessible_get_attributes"
  atspiAttributes :: Ref -> ErrorOut -> IO Ref
foreign import ccall "atspi_accessible_get_process_id"
  atspiPid :: Ref -> ErrorOut -> IO CUInt
foreign import ccall "atspi_accessible_get_state_set"
  atspiStates :: Ref -> IO Ref
foreign import ccall "atspi_state_set_contains"
  atspiHasState :: Ref -> CInt -> IO CInt
foreign import ccall "atspi_accessible_get_component_iface"
  atspiComponent :: Ref -> IO Ref
foreign import ccall "atspi_component_get_extents"
  atspiExtents :: Ref -> CInt -> ErrorOut -> IO (Ptr CInt)
foreign import ccall "atspi_component_grab_focus"
  atspiGrabFocus :: Ref -> ErrorOut -> IO CInt
foreign import ccall "atspi_component_scroll_to"
  atspiScroll :: Ref -> CInt -> ErrorOut -> IO CInt
foreign import ccall "atspi_accessible_get_text_iface"
  atspiText :: Ref -> IO Ref
foreign import ccall "atspi_text_get_text"
  atspiGetText :: Ref -> CInt -> CInt -> ErrorOut -> IO CString
foreign import ccall "atspi_accessible_get_editable_text_iface"
  atspiEditable :: Ref -> IO Ref
foreign import ccall "atspi_editable_text_set_text_contents"
  atspiSetText :: Ref -> CString -> ErrorOut -> IO CInt
foreign import ccall "atspi_accessible_get_action_iface"
  atspiAction :: Ref -> IO Ref
foreign import ccall "atspi_action_get_n_actions"
  atspiActionCount :: Ref -> ErrorOut -> IO CInt
foreign import ccall "atspi_action_get_action_name"
  atspiActionName :: Ref -> CInt -> ErrorOut -> IO CString
foreign import ccall "atspi_action_do_action"
  atspiDoAction :: Ref -> CInt -> ErrorOut -> IO CInt

foreign import ccall "g_hash_table_lookup"
  gHashLookup :: Ref -> CString -> IO CString
foreign import ccall "g_quark_from_string"
  gQuark :: CString -> IO CUInt
foreign import ccall "g_main_context_new"
  gContextNew :: IO Ref
foreign import ccall "g_main_context_iteration"
  gIteration :: Ref -> CInt -> IO CInt
foreign import ccall "g_timeout_source_new"
  gTimeoutSource :: CUInt -> IO Ref
foreign import ccall "g_source_attach"
  gAttach :: Ref -> Ref -> IO CUInt
type SourceCallback = Ref -> IO CInt
foreign import ccall "wrapper"
  sourceCallback :: SourceCallback -> IO (FunPtr SourceCallback)
foreign import ccall "g_source_set_callback"
  gSetCallback :: Ref -> FunPtr SourceCallback -> Ref -> FunPtr (Ref -> IO ()) -> IO ()
foreign import ccall "g_utf8_normalize"
  gNormalize :: CString -> CLong -> CInt -> IO CString
foreign import ccall "g_bus_get_sync"
  gBusGet :: CInt -> Ref -> ErrorOut -> IO Ref
foreign import ccall "g_dbus_connection_call_sync"
  gBusCall :: Ref -> CString -> CString -> CString -> CString -> Ref -> Ref ->
    CInt -> CInt -> Ref -> ErrorOut -> IO Ref
foreign import ccall "g_variant_parse"
  gVariantParse :: Ref -> CString -> CString -> Ptr CString -> ErrorOut -> IO Ref
foreign import ccall "g_variant_get_child_value"
  gVariantChild :: Ref -> CSize -> IO Ref
foreign import ccall "g_variant_get_variant"
  gVariantUnbox :: Ref -> IO Ref
foreign import ccall "g_variant_is_of_type"
  gVariantIsType :: Ref -> CString -> IO CInt
foreign import ccall "g_variant_get_boolean"
  gVariantBool :: Ref -> IO CInt

foreign import ccall "XOpenDisplay"
  xOpen :: CString -> IO Ref
foreign import ccall "XDefaultRootWindow"
  xRoot :: Ref -> IO Window
foreign import ccall "XDefaultScreen"
  xScreen :: Ref -> IO CInt
foreign import ccall "XInternAtom"
  xAtom :: Ref -> CString -> CInt -> IO Atom
foreign import ccall "XGetWindowProperty"
  xProperty :: Ref -> Window -> Atom -> CLong -> CLong -> CInt -> Atom ->
    Ptr Atom -> Ptr CInt -> Ptr CULong -> Ptr CULong -> Ptr (Ptr CULong) -> IO CInt
foreign import ccall "XTranslateCoordinates"
  xTranslate :: Ref -> Window -> Window -> CInt -> CInt ->
    Ptr CInt -> Ptr CInt -> Ptr Window -> IO CInt
foreign import ccall "XQueryTree"
  xTree :: Ref -> Window -> Ptr Window -> Ptr Window -> Ptr (Ptr Window) -> Ptr CUInt -> IO CInt
foreign import ccall "XGetInputFocus"
  xFocus :: Ref -> Ptr Window -> Ptr CInt -> IO CInt
foreign import ccall "XGrabKeyboard"
  xGrabKeyboard :: Ref -> Window -> CInt -> CInt -> CInt -> CULong -> IO CInt
foreign import ccall "XUngrabKeyboard"
  xUngrabKeyboard :: Ref -> CULong -> IO CInt
type XErrorHandler = Ref -> Ref -> IO CInt
foreign import ccall "wrapper"
  errorHandler :: XErrorHandler -> IO (FunPtr XErrorHandler)
foreign import ccall "XSetErrorHandler"
  xSetErrorHandler :: FunPtr XErrorHandler -> IO (FunPtr XErrorHandler)
foreign import ccall "XSendEvent"
  xSendEvent :: Ref -> Window -> CInt -> CLong -> Ref -> IO CInt
foreign import ccall "XSync"
  xSync :: Ref -> CInt -> IO CInt
foreign import ccall "XKeysymToKeycode"
  xKeycode :: Ref -> Keysym -> IO Keycode
foreign import ccall "XkbKeycodeToKeysym"
  xKeysym :: Ref -> Keycode -> CInt -> CInt -> IO Keysym
foreign import ccall "XkbLockModifiers"
  xLockModifiers :: Ref -> CUInt -> CUInt -> CUInt -> IO CInt
foreign import ccall "XkbGetState"
  xKeyboardState :: Ref -> CUInt -> Ref -> IO CInt
foreign import ccall "XDisplayKeycodes"
  xKeycodeRange :: Ref -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall "XGetKeyboardMapping"
  xReadMap :: Ref -> Keycode -> CInt -> Ptr CInt -> IO (Ptr Keysym)
foreign import ccall "XChangeKeyboardMapping"
  xWriteMap :: Ref -> CInt -> CInt -> Ptr Keysym -> CInt -> IO CInt
foreign import ccall "XTestQueryExtension"
  xTestPresent :: Ref -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt
foreign import ccall "XTestFakeKeyEvent"
  xTestKey :: Ref -> CUInt -> CInt -> CULong -> IO CInt
foreign import ccall "XTestFakeMotionEvent"
  xTestMotion :: Ref -> CInt -> CInt -> CInt -> CULong -> IO CInt
foreign import ccall "XTestFakeButtonEvent"
  xTestButton :: Ref -> CUInt -> CInt -> CULong -> IO CInt

stateEnabled, stateFocused, stateShowing :: CInt
stateEnabled = 8
stateFocused = 12
stateShowing = 25

rolePassword, roleApplication :: CInt
rolePassword = 40
roleApplication = 75

windowAtom :: Atom
windowAtom = 33

grabAsync :: CInt
grabAsync = 1

coreKeyboard, lockMask :: CUInt
coreKeyboard = 0x100
lockMask = 2

unicodeKeysym :: Keysym
unicodeKeysym = 0x1000000
