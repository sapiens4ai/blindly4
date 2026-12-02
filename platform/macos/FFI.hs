module FFI where

import Data.Int (Int32)
import Data.Word (Word16, Word32, Word64)
import Foreign.C.String (CString)
import Foreign.C.Types (CDouble (..), CFloat (..), CInt (..), CLong (..), CUChar (..), CULong (..))
import Foreign.Ptr (Ptr)

type Ref = Ptr ()

foreign import ccall "NSApplicationLoad"
  nsApplicationLoad :: IO CUChar
foreign import ccall "&NSAppKitVersionNumber"
  nsAppKitVersionNumber :: Ptr CDouble
foreign import ccall "objc_getClass"
  objcGetClass :: CString -> IO Ref
foreign import ccall "sel_registerName"
  selRegisterName :: CString -> IO Ref
foreign import ccall "objc_autoreleasePoolPush"
  objcAutoreleasePoolPush :: IO Ref
foreign import ccall "objc_autoreleasePoolPop"
  objcAutoreleasePoolPop :: Ref -> IO ()
foreign import ccall "objc_msgSend"
  sendObject :: Ref -> Ref -> IO Ref
foreign import ccall "objc_msgSend"
  sendPid :: Ref -> Ref -> IO CInt
foreign import ccall "objc_msgSend"
  sendInteger :: Ref -> Ref -> IO CLong
foreign import ccall "objc_msgSend"
  sendBool :: Ref -> Ref -> IO CUChar
foreign import ccall "objc_msgSend"
  sendObjectPid :: Ref -> Ref -> CInt -> IO Ref
foreign import ccall "objc_msgSend"
  sendObjectArg :: Ref -> Ref -> Ref -> IO Ref
foreign import ccall "objc_msgSend"
  sendBoolArg :: Ref -> Ref -> Ref -> IO CUChar
foreign import ccall "objc_msgSend"
  sendBoolArgs :: Ref -> Ref -> Ref -> Ref -> IO CUChar

foreign import ccall "CFGetTypeID"
  cfGetTypeID :: Ref -> IO CULong
foreign import ccall "CFEqual"
  cfEqual :: Ref -> Ref -> IO CUChar
foreign import ccall "CFStringGetTypeID"
  cfStringGetTypeID :: IO CULong
foreign import ccall "CFStringGetLength"
  cfStringGetLength :: Ref -> IO CLong
foreign import ccall "CFStringGetMaximumSizeForEncoding"
  cfStringGetMaximumSizeForEncoding :: CLong -> Word32 -> IO CLong
foreign import ccall "CFStringGetBytes"
  cfStringGetBytes :: Ref -> CLong -> CLong -> Word32 -> CUChar -> CUChar -> Ptr CUChar -> CLong -> Ptr CLong -> IO CLong
foreign import ccall "CFStringCreateWithBytes"
  cfStringCreateWithBytes :: Ref -> Ptr CUChar -> CLong -> Word32 -> CUChar -> IO Ref
foreign import ccall "CFStringCreateMutableCopy"
  cfStringCreateMutableCopy :: Ref -> CLong -> Ref -> IO Ref
foreign import ccall "CFStringNormalize"
  cfStringNormalize :: Ref -> CLong -> IO ()
foreign import ccall "CFBooleanGetTypeID"
  cfBooleanGetTypeID :: IO CULong
foreign import ccall "CFBooleanGetValue"
  cfBooleanGetValue :: Ref -> IO CUChar
foreign import ccall "CFArrayGetTypeID"
  cfArrayGetTypeID :: IO CULong
foreign import ccall "CFArrayGetCount"
  cfArrayGetCount :: Ref -> IO CLong
foreign import ccall "CFArrayGetValueAtIndex"
  cfArrayGetValueAtIndex :: Ref -> CLong -> IO Ref
foreign import ccall "CFArrayCreate"
  cfArrayCreate :: Ref -> Ptr Ref -> CLong -> Ptr Ref -> IO Ref
foreign import ccall "CFDataGetTypeID"
  cfDataGetTypeID :: IO CULong
foreign import ccall "CFDataGetLength"
  cfDataGetLength :: Ref -> IO CLong
foreign import ccall "CFDataGetBytePtr"
  cfDataGetBytePtr :: Ref -> IO (Ptr CUChar)
foreign import ccall "CFDataCreate"
  cfDataCreate :: Ref -> Ptr CUChar -> CLong -> IO Ref
foreign import ccall "CFDictionaryCreate"
  cfDictionaryCreate :: Ref -> Ptr Ref -> Ptr Ref -> CLong -> Ptr Ref -> Ptr Ref -> IO Ref
foreign import ccall "&kCFBooleanTrue"
  cfBooleanTrue :: Ptr Ref
foreign import ccall "&kCFTypeArrayCallBacks"
  cfTypeArrayCallBacks :: Ptr Ref
foreign import ccall "&kCFTypeDictionaryKeyCallBacks"
  cfTypeDictionaryKeyCallBacks :: Ptr Ref
foreign import ccall "&kCFTypeDictionaryValueCallBacks"
  cfTypeDictionaryValueCallBacks :: Ptr Ref
foreign import ccall "&kCFRunLoopDefaultMode"
  cfRunLoopDefaultMode :: Ptr Ref
foreign import ccall "CFRunLoopGetMain"
  cfRunLoopGetMain :: IO Ref
foreign import ccall "CFRunLoopSourceCreate"
  cfRunLoopSourceCreate :: Ref -> CLong -> Ptr () -> IO Ref
foreign import ccall "CFRunLoopAddSource"
  cfRunLoopAddSource :: Ref -> Ref -> Ref -> IO ()
foreign import ccall "CFRunLoopRunInMode"
  cfRunLoopRunInMode :: Ref -> Double -> CUChar -> IO CInt

foreign import ccall "AXIsProcessTrusted"
  axIsProcessTrusted :: IO CUChar
foreign import ccall "AXIsProcessTrustedWithOptions"
  axIsProcessTrustedWithOptions :: Ref -> IO CUChar
foreign import ccall "&kAXTrustedCheckOptionPrompt"
  axTrustedCheckOptionPrompt :: Ptr Ref
foreign import ccall "AXUIElementCreateSystemWide"
  axCreateSystemWide :: IO Ref
foreign import ccall "AXUIElementCreateApplication"
  axCreateApplication :: CInt -> IO Ref
foreign import ccall "AXUIElementSetMessagingTimeout"
  axSetMessagingTimeout :: Ref -> CFloat -> IO CInt
foreign import ccall "AXUIElementGetPid"
  axGetPid :: Ref -> Ptr CInt -> IO CInt
foreign import ccall "AXUIElementCopyAttributeValue"
  axCopyAttributeValue :: Ref -> Ref -> Ptr Ref -> IO CInt
foreign import ccall "AXUIElementCopyMultipleAttributeValues"
  axCopyMultipleAttributeValues :: Ref -> Ref -> Word32 -> Ptr Ref -> IO CInt
foreign import ccall "AXUIElementGetAttributeValueCount"
  axGetAttributeValueCount :: Ref -> Ref -> Ptr CLong -> IO CInt
foreign import ccall "AXUIElementCopyAttributeValues"
  axCopyAttributeValues :: Ref -> Ref -> CLong -> CLong -> Ptr Ref -> IO CInt
foreign import ccall "AXUIElementCopyElementAtPosition"
  axCopyElementAtPosition :: Ref -> CFloat -> CFloat -> Ptr Ref -> IO CInt
foreign import ccall "AXUIElementIsAttributeSettable"
  axIsAttributeSettable :: Ref -> Ref -> Ptr CUChar -> IO CInt
foreign import ccall "AXUIElementCopyActionNames"
  axCopyActionNames :: Ref -> Ptr Ref -> IO CInt
foreign import ccall "AXUIElementSetAttributeValue"
  axSetAttributeValue :: Ref -> Ref -> Ref -> IO CInt
foreign import ccall "AXUIElementPerformAction"
  axPerformAction :: Ref -> Ref -> IO CInt
foreign import ccall "AXUIElementGetTypeID"
  axUIElementGetTypeID :: IO CULong
foreign import ccall "AXValueGetTypeID"
  axValueGetTypeID :: IO CULong
foreign import ccall "AXValueGetType"
  axValueGetType :: Ref -> IO Word32
foreign import ccall "AXValueGetValue"
  axValueGetValue :: Ref -> Word32 -> Ptr a -> IO CUChar

foreign import ccall "CGEventSourceCreate"
  cgEventSourceCreate :: Int32 -> IO Ref
foreign import ccall "CGEventCreateKeyboardEvent"
  cgEventCreateKeyboardEvent :: Ref -> Word16 -> CUChar -> IO Ref
foreign import ccall "CGEventKeyboardSetUnicodeString"
  cgEventKeyboardSetUnicodeString :: Ref -> CULong -> Ptr Word16 -> IO ()
foreign import ccall "CGEventCreateMouseEvent"
  cgEventCreateMouseEvent :: Ref -> Word32 -> Double -> Double -> Word32 -> IO Ref
foreign import ccall "CGEventCreateScrollWheelEvent2"
  cgEventCreateScrollWheelEvent2 :: Ref -> Word32 -> Word32 -> Int32 -> Int32 -> Int32 -> IO Ref
foreign import ccall "CGEventSetLocation"
  cgEventSetLocation :: Ref -> Double -> Double -> IO ()
foreign import ccall "CGEventSetFlags"
  cgEventSetFlags :: Ref -> Word64 -> IO ()
foreign import ccall "CGEventPost"
  cgEventPost :: Word32 -> Ref -> IO ()
foreign import ccall "TISCopyCurrentKeyboardInputSource"
  tisCopyCurrentKeyboardInputSource :: IO Ref
foreign import ccall "TISCopyCurrentASCIICapableKeyboardLayoutInputSource"
  tisCopyCurrentASCIICapableKeyboardLayoutInputSource :: IO Ref
foreign import ccall "TISGetInputSourceProperty"
  tisGetInputSourceProperty :: Ref -> Ref -> IO Ref
foreign import ccall "&kTISPropertyInputSourceID"
  tisPropertyInputSourceID :: Ptr Ref
