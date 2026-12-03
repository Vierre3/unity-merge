-- | Git merge driver entry point.
--
-- Git calls:  unity-merge %O %A %B %P
--   %O = base (common ancestor), %A = ours, %B = theirs, %P = path in repo.
-- We must write the result into %A and exit 0 if clean, non-zero on conflict.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..))
import System.IO (hPutStrLn, readFile', stderr)
import Unity.Merge
import Unity.Yaml

main :: IO ()
main = do
  args <- getArgs
  case args of
    [b, o, t]    -> run b o t o
    [b, o, t, p] -> run b o t p
    _ -> do
      hPutStrLn stderr "usage: unity-merge BASE OURS THEIRS [PATH]"
      exitWith (ExitFailure 2)

run :: FilePath -> FilePath -> FilePath -> String -> IO ()
run basePath oursPath theirsPath displayName = do
  -- readFile' is strict: we overwrite oursPath below, so read it fully first.
  parsed <- traverse (fmap parseUnity . readFile') [basePath, oursPath, theirsPath]
  case sequence parsed of
    Left err -> do
      -- Not a Unity YAML file we understand: let git treat it as a conflict.
      hPutStrLn stderr ("unity-merge: " ++ displayName ++ ": " ++ err)
      exitWith (ExitFailure 2)
    Right [base, ours, theirs] -> do
      let (merged, conflicts) = mergeUnity base ours theirs
      writeFile oursPath (renderUnity merged)
      if null conflicts
        then exitWith ExitSuccess
        else do
          hPutStrLn stderr ("unity-merge: " ++ displayName ++ ": "
                            ++ show (length conflicts) ++ " conflict(s)")
          mapM_ (hPutStrLn stderr . ("  " ++) . describe) conflicts
          exitWith (ExitFailure 1)
    Right _ -> error "unreachable"

describe :: Conflict -> String
describe (BothChanged fid) =
  "object &" ++ show fid ++ " changed on both sides (kept ours)"
describe (DanglingRef from to) =
  "object &" ++ show from ++ " references missing object &" ++ show to
