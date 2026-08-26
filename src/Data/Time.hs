module Data.Time (getMTime) where

import Foreign
import Foreign.C.String
import Data.Int

-- On Linux x86_64, the struct stat returned holds file information. The total
-- size if 144 bytes, and at fofset 88 we will find the st_mtime field.
--
-- This is extremely hacking ahaha, and it only works on machines like mine
foreign import ccall "stat" c_stat :: CString -> Ptr Word8 -> IO Int

-- | Get the last modified time of a file, in seconds since epoch
getMTime :: FilePath -> IO (Maybe Int64)
getMTime path =
    withCString path $ \cpath ->
    allocaBytes 144 $ \buf -> do
        ret <- c_stat cpath buf
        if ret /= 0
            then return Nothing
            else Just <$> (peekByteOff buf 88 :: IO Int64)