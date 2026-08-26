module Process.FolderManager.FolderScanner
  ( folderScanner
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad.IO.Class
import Data.Bits ((.&.))
import Data.List (sort)
import Data.Word
import Foreign
import Foreign.C.String
import System.Directory (listDirectory)

import Data.Path
import Node
import Process.Protocol

-- | Poll the folder tree and notify the manager when the set of files changes.
-- Upon start-up, scans the folder once and reports to the manager, and then only
-- sends subsequent reports after a change has been detected.
folderScanner :: Pid -> FilePath -> Int -> ProcessM ()
folderScanner managerPid root period = do
    files <- liftIO $ scanFolder root
    send managerPid (FolderSnapshot files)
    loop files
  where
    loop previous = do
        liftIO $ threadDelay period
        current <- liftIO $ scanFolder root
        if current == previous
            then loop previous
            else do
                send managerPid (FolderSnapshot current)
                loop current

-- | Given a filepath to a root, returns all the file reachable from that root
-- folder. Does not recursively scan . and ..
scanFolder :: FilePath -> IO [FilePath]
scanFolder root =
    sort <$> scanDirectory ""
  where
    -- two mutually recursive functions, that together fetches all regular files
    -- reachable from a project root.
    scanDirectory :: FilePath -> IO [FilePath]
    scanDirectory relDir = do
        let absDir = joinPath root relDir
        entries <- listDirectory absDir
        fmap concat $ mapM (scanEntry relDir) (filter safeName entries)

    scanEntry :: FilePath -> FilePath -> IO [FilePath]
    scanEntry relDir name = do
        let rel = joinPath relDir name
            absPath = joinPath root rel
        kind <- pathKind absPath
        case kind of
          RegularFile -> return [rel]
          Directory   -> scanDirectory rel
          Other       -> return []

-- | A name is safe to inspect if it is any other name than . or ..
safeName :: FilePath -> Bool
safeName name =
    name /= "." && name /= ".." && name /= ".microsync" && '/' `notElem` name

-- | Kinds of paths.
data PathKind
  = RegularFile -- ^ A regular file
  | Directory   -- ^ A directoy
  | Other       -- ^ Something else, perhaps a symlink

foreign import ccall "lstat" c_lstat :: CString -> Ptr Word8 -> IO Int

-- | Given a path to a file, inspect which kind it is
pathKind :: FilePath -> IO PathKind
pathKind path =
    withCString path $ \cpath ->
    allocaBytes statSize $ \buf -> do
        ret <- c_lstat cpath buf
        if ret /= 0
            then return Other
            else modeToKind <$> (peekByteOff buf statModeOffset :: IO Word32)

modeToKind :: Word32 -> PathKind
modeToKind mode
  | fileType == regularFileMode = RegularFile
  | fileType == directoryMode   = Directory
  | otherwise                   = Other
  where
    fileType = mode .&. fileTypeMask

-- Linux x86_64 struct stat layout. This matches the prototype FFI style used
-- by Data.Time in this example application.
statSize :: Int
statSize = 144

statModeOffset :: Int
statModeOffset = 24

fileTypeMask :: Word32
fileTypeMask = 0o170000

regularFileMode :: Word32
regularFileMode = 0o100000

directoryMode :: Word32
directoryMode = 0o040000
