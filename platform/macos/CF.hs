module CF where

import Control.Monad (forM)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as Text
import Data.Word (Word32)
import Foreign.C.String (withCString)
import Foreign.C.Types (CUChar, CULong)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, withArrayLen)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (castPtr, nullPtr)
import Foreign.Storable (peek, peekElemOff)

import Core
import FFI

cls, sel :: String -> IO Ref
cls name = withCString name objcGetClass
sel name = withCString name selRegisterName

msg :: Ref -> String -> IO Ref
msg ref name = sel name >>= sendObject ref

needed :: Text -> IO (Maybe a) -> Blind a
needed message request = liftIO request >>= orRefuse (unexpected message)

created :: Text -> IO Ref -> Blind Ref
created call = needed call . fmap nullable

confirm :: Text -> IO CUChar -> Blind ()
confirm call request = liftIO request >>= \ok -> ensure (ok /= 0) (unexpected call)

nullable :: Ref -> Maybe Ref
nullable ref = if ref == nullPtr then Nothing else Just ref

readTyped :: IO CULong -> Ref -> (Ref -> IO (Maybe a)) -> IO (Maybe a)
readTyped typeID ref readValue = case nullable ref of
  Nothing -> pure Nothing
  Just value -> do
    matches <- (==) <$> cfGetTypeID value <*> typeID
    if matches then readValue value else pure Nothing

utf8 :: Word32
utf8 = 0x08000100

readString :: Ref -> IO (Maybe Text)
readString ref = readTyped cfStringGetTypeID ref $ \string -> do
  units <- cfStringGetLength string
  capacity <- cfStringGetMaximumSizeForEncoding units utf8
  if capacity < 0 then pure Nothing else
    allocaBytes (max 1 (fromIntegral capacity)) $ \buffer -> alloca $ \used -> do
      converted <- cfStringGetBytes string 0 units utf8 0 0 buffer capacity used
      if converted /= units then pure Nothing else do
        size <- fromIntegral <$> peek used
        bytes <- BS.packCStringLen (castPtr buffer, size)
        pure (either (const Nothing) Just (Text.decodeUtf8' bytes))

createString :: Text -> Blind Ref
createString text = created "CFStringCreateWithBytes" $ BS.useAsCStringLen (Text.encodeUtf8 text) $ \(bytes, size) ->
  cfStringCreateWithBytes nullPtr (castPtr bytes) (fromIntegral size) utf8 0

readBool :: Ref -> IO (Maybe Bool)
readBool ref = readTyped cfBooleanGetTypeID ref (fmap (Just . (/= 0)) . cfBooleanGetValue)

readArray :: Ref -> IO (Maybe [Ref])
readArray ref = readTyped cfArrayGetTypeID ref $ \array -> do
  count <- cfArrayGetCount array
  Just <$> forM [0 .. count - 1] (cfArrayGetValueAtIndex array)

createArray :: [Ref] -> Blind Ref
createArray refs = created "CFArrayCreate" $ withArrayLen refs $ \count items ->
  cfArrayCreate nullPtr items (fromIntegral count) cfTypeArrayCallBacks

createData :: ByteString -> Blind Ref
createData bytes = created "CFDataCreate" $ BS.useAsCStringLen bytes $ \(buffer, size) ->
  cfDataCreate nullPtr (castPtr buffer) (fromIntegral size)

createDictionary :: Ref -> Ref -> Blind Ref
createDictionary key value = created "CFDictionaryCreate" $
  with key $ \keys -> with value $ \values ->
    cfDictionaryCreate nullPtr keys values 1 cfTypeDictionaryKeyCallBacks cfTypeDictionaryValueCallBacks

readAXPair :: Word32 -> Ref -> IO (Maybe (Double, Double))
readAXPair expected ref = readTyped axValueGetTypeID ref $ \value -> do
  actual <- axValueGetType value
  if actual /= expected then pure Nothing else allocaArray 2 $ \result -> do
    ok <- axValueGetValue value expected result
    if ok == 0 then pure Nothing else Just <$> ((,) <$> peek result <*> peekElemOff result 1)
