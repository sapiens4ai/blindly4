module FFI
  ( Ref, Code, DWord, Guid, withGuid, ptrToMaybe
  , automationClass, automationIid, automation2Iid, element3Iid
  , invokeIid, scrollIid, valueIid, textIid
  , slot, call0, call1, call2, callCode, callTimeout, callProperty, callPattern, callCompare
  , coInitialize, coCreate, bstrLength, bstrAlloc
  , dpiAware, createEvent
  , windowAttribute, className, windowProcess, inputDesktop, userObjectInfo
  , windowAt, ancestor, openProcess, processImage, normalizeString
  , sendInput, clipboardSequence
  , getClipData, globalAlloc, globalFree, globalLock, globalUnlock, globalSize
  , metaBits, newMetaFile, present, processIntegrity, guiFocus
  ) where

import Data.Maybe (fromMaybe)
import Foreign
import Foreign.C (CWString)
import System.Win32.Types (ptrToMaybe)

type Ref = Ptr ()
type Code = Int32
type DWord = Word32
type WinBool = Int32
data Guid = Guid Word64 Word64

withGuid :: Guid -> (Ref -> IO a) -> IO a
withGuid (Guid fields bytes) action = withArray [fields, byteSwap64 bytes] (action . castPtr)

automationClass, automationIid, automation2Iid, element3Iid :: Guid
automationClass = Guid 0x460cb25fe22ad333 0x83d00581107395c9
automationIid = Guid 0x452ad9d030cbe57d 0xab137ac5ac4825ee
automation2Iid = Guid 0x49d00c9d34723aff 0x98967ab52df8cd8a
element3Iid = Guid 0x4a01aee08471df34 0xa7de7db9af12c296

invokeIid, scrollIid, valueIid, textIid :: Guid
invokeIid = Guid 0x46d58ea6fb377fbe 0x9c736499642d3059
scrollIid = Guid 0x4f19d015b488300f 0x9c29bb595e3645ef
valueIid = Guid 0x4cd60844a94cd8b1 0x9d2d640537ab39e9
textIid = Guid 0x42c9358332eba289 0x9c593b6d9a1e9b6a

slot :: Ref -> Int -> IO (FunPtr a)
slot ref index = peek (castPtr ref) >>= flip peekElemOff index

foreign import ccall "dynamic" call0 :: FunPtr (Ref -> IO Code) -> Ref -> IO Code
foreign import ccall "dynamic" call1 :: FunPtr (Ref -> Ptr a -> IO Code) -> Ref -> Ptr a -> IO Code
foreign import ccall "dynamic" call2 :: FunPtr (Ref -> Ref -> Ptr a -> IO Code) -> Ref -> Ref -> Ptr a -> IO Code
foreign import ccall "dynamic" callCode :: FunPtr (Ref -> Code -> Ptr a -> IO Code) -> Ref -> Code -> Ptr a -> IO Code
foreign import ccall "dynamic" callTimeout :: FunPtr (Ref -> DWord -> IO Code) -> Ref -> DWord -> IO Code
foreign import ccall "dynamic" callProperty :: FunPtr (Ref -> Code -> WinBool -> Ref -> IO Code)
  -> Ref -> Code -> WinBool -> Ref -> IO Code
foreign import ccall "dynamic" callPattern :: FunPtr (Ref -> Code -> Ref -> Ptr Ref -> IO Code)
  -> Ref -> Code -> Ref -> Ptr Ref -> IO Code
foreign import ccall "dynamic" callCompare :: FunPtr (Ref -> Ref -> Ref -> Ptr WinBool -> IO Code)
  -> Ref -> Ref -> Ref -> Ptr WinBool -> IO Code

foreign import ccall "CoInitializeEx" coInitialize :: Ref -> DWord -> IO Code
foreign import ccall "CoCreateInstance" coCreate :: Ref -> Ref -> DWord -> Ref -> Ptr Ref -> IO Code
foreign import ccall unsafe "SysStringLen" bstrLength :: CWString -> IO DWord
foreign import ccall unsafe "SysAllocStringLen" bstrAlloc :: CWString -> DWord -> IO CWString

foreign import ccall unsafe "SetProcessDpiAwarenessContext" dpiAware :: IntPtr -> IO WinBool
foreign import ccall unsafe "CreateEventW" createEvent :: Ref -> WinBool -> WinBool -> CWString -> IO Ref
foreign import ccall "DwmGetWindowAttribute" windowAttribute :: Ref -> DWord -> Ptr DWord -> DWord -> IO Code
foreign import ccall unsafe "GetClassNameW" className :: Ref -> CWString -> Code -> IO Code
foreign import ccall unsafe "GetWindowThreadProcessId" windowProcess :: Ref -> Ptr DWord -> IO DWord
foreign import ccall unsafe "GetGUIThreadInfo" guiThreadInfo :: DWord -> Ref -> IO WinBool
foreign import ccall unsafe "OpenInputDesktop" inputDesktop :: DWord -> WinBool -> DWord -> IO Ref
foreign import ccall unsafe "GetUserObjectInformationW" userObjectInfo :: Ref -> Code -> Ref -> DWord -> Ptr DWord -> IO WinBool
foreign import ccall unsafe "WindowFromPoint" windowAt :: Int64 -> IO Ref
foreign import ccall unsafe "GetAncestor" ancestor :: Ref -> DWord -> IO Ref
foreign import ccall unsafe "OpenProcess" openProcess :: DWord -> WinBool -> DWord -> IO Ref
foreign import ccall "QueryFullProcessImageNameW" processImage :: Ref -> DWord -> CWString -> Ptr DWord -> IO WinBool
foreign import ccall unsafe "OpenProcessToken" openToken :: Ref -> DWord -> Ptr Ref -> IO WinBool
foreign import ccall unsafe "GetTokenInformation" tokenInfo :: Ref -> Code -> Ref -> DWord -> Ptr DWord -> IO WinBool
foreign import ccall unsafe "GetSidSubAuthorityCount" sidCount :: Ref -> IO (Ptr Word8)
foreign import ccall unsafe "GetSidSubAuthority" sidAuthority :: Ref -> DWord -> IO (Ptr DWord)
foreign import ccall "NormalizeString" normalizeString :: Code -> CWString -> Code -> CWString -> Code -> IO Code

foreign import ccall "SendInput" sendInput :: DWord -> Ref -> Code -> IO DWord

foreign import ccall unsafe "GetClipboardSequenceNumber" clipboardSequence :: IO DWord
foreign import ccall "GetClipboardData" getClipData :: DWord -> IO Ref
foreign import ccall unsafe "GlobalAlloc" globalAlloc :: DWord -> WordPtr -> IO Ref
foreign import ccall unsafe "GlobalFree" globalFree :: Ref -> IO Ref
foreign import ccall unsafe "GlobalLock" globalLock :: Ref -> IO Ref
foreign import ccall unsafe "GlobalUnlock" globalUnlock :: Ref -> IO WinBool
foreign import ccall unsafe "GlobalSize" globalSize :: Ref -> IO WordPtr
foreign import ccall "GetEnhMetaFileBits" metaBits :: Ref -> DWord -> Ref -> IO DWord
foreign import ccall "SetEnhMetaFileBits" newMetaFile :: DWord -> Ref -> IO Ref

present :: IO WinBool -> IO a -> IO (Maybe a)
present check readValue = check >>= \ok -> if ok == 0 then pure Nothing else Just <$> readValue

processIntegrity :: Ref -> IO (Maybe DWord)
processIntegrity process = alloca $ \out -> do
  token <- fromMaybe nullPtr <$> present (openToken process 8 out) (peek out)
  if token == nullPtr then pure Nothing else
    allocaBytesAligned 128 8 $ \label -> alloca $ \size -> do
      sid <- present (tokenInfo token 25 label 128 size) (peek (castPtr label))
      case sid of
        Nothing -> pure Nothing
        Just ref -> do
          count <- sidCount ref >>= peek
          if count == 0 then pure Nothing else Just <$> (sidAuthority ref (fromIntegral count - 1) >>= peek)

guiFocus :: IO (Maybe Ref)
guiFocus = allocaBytesAligned 72 8 $ \info -> do
  pokeByteOff info 0 (72 :: DWord)
  ok <- guiThreadInfo 0 info
  if ok == 0 then pure Nothing else do
    mode <- peekByteOff info 4
    if (mode :: DWord) .&. 30 == 0 then ptrToMaybe <$> peekByteOff info 16 else pure Nothing
