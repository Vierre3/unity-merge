-- | Git merge driver entry point.
--
-- Git calls:  unity-merge %O %A %B %P
--   %O = base (common ancestor), %A = ours, %B = theirs, %P = path in repo.
-- We must write the result into %A and exit 0 if clean, non-zero on conflict.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..), exitSuccess)
import System.IO (hPutStrLn, readFile', stderr)
import Unity.Merge
import Unity.Yaml

main :: IO ()
main = getArgs >>= args where
    args [b, o, t] = run b o t o
    args [b, o, t, p] = run b o t p
    args _ = error2 "usage: unity-merge BASE OURS THEIRS [PATH]"

run :: FilePath -> FilePath -> FilePath -> String -> IO ()
run basePath oursPath theirsPath displayName =
    -- readFile' is strict: we overwrite oursPath below, so read it fully first.
    traverse ((<$>) parseUnity . readFile') [basePath, oursPath, theirsPath]
        >>= parsed . sequence where
            -- Not a Unity YAML file we understand: let git treat it as a conflict.
            parsed (Left err) = error2 ("unity-merge: " ++ displayName ++ ": " ++ err)
            parsed (Right [base, ours, theirs]) =
                (\(merged, conflicts) -> writeFile oursPath (renderUnity merged)
                    >> files conflicts) $ mergeUnity base ours theirs
            parsed (Right _) = error "unreachable"

            files [] = exitSuccess
            files conflicts = hPutStrLn stderr ("unity-merge: " ++ displayName
                ++ ": " ++ show (length conflicts) ++ " conflict(s)")
                >> traverse (hPutStrLn stderr . ("  " ++) . describe) conflicts -- mapM_
                >> exitWith (ExitFailure 1)

describe :: Conflict -> String
describe (BothChanged fid) =
    "object &" ++ show fid ++ " changed on both sides (kept ours)"
describe (DanglingRef from to) =
    "object &" ++ show from ++ " references missing object &" ++ show to

error2 :: String -> IO ()
error2 err = hPutStrLn stderr err >> exitWith (ExitFailure 2)
