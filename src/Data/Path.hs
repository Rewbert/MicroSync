module Data.Path
  ( joinPath
  , stripRoot
  ) where

-- | Joins two path fragments with a single slash.
joinPath :: FilePath -> FilePath -> FilePath
joinPath "" path = path
joinPath path "" = path
joinPath path rel
  | last path == '/' = path ++ rel
  | otherwise        = path ++ "/" ++ rel

-- | Strip the sync root from an absolute path, producing a relative path.
stripRoot :: FilePath -> FilePath -> Maybe FilePath
stripRoot root path
  | path == cleanRoot = Just ""
  | otherwise         = stripPrefixChars (rootPrefix cleanRoot) path
  where
    cleanRoot = dropTrailingSlashes root

rootPrefix :: FilePath -> FilePath
rootPrefix "/"  = "/"
rootPrefix root = root ++ "/"

dropTrailingSlashes :: FilePath -> FilePath
dropTrailingSlashes path
  | length path <= 1 = path
  | last path == '/' = dropTrailingSlashes (init path)
  | otherwise        = path

stripPrefixChars :: String -> String -> Maybe String
stripPrefixChars [] ys = Just ys
stripPrefixChars _ [] = Nothing
stripPrefixChars (x:xs) (y:ys)
  | x == y    = stripPrefixChars xs ys
  | otherwise = Nothing
