-- | Git merge driver entry point, and its setup commands.
--
-- Git calls:  unity-merge %O %A %B %P
--   %O = base (common ancestor), %A = ours, %B = theirs, %P = path in repo.
-- We must write the result into %A and exit 0 if clean, non-zero on conflict.
module Main (main) where

import qualified Data.ByteString.Char8 as B
import Data.Version (showVersion)
import Install
import Paths_unity_merge (version)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..), exitSuccess)
import System.IO (IOMode (..), hPutStr, hPutStrLn, hSetBinaryMode, stderr, withBinaryFile)
import System.Process (readProcessWithExitCode)
import Unity.Merge
import Unity.Report
import Unity.Yaml

main :: IO ()
main = hSetBinaryMode stderr True >> getArgs >>= args where
    args ["install"] = install Repo
    args ["install", "--local"] = install Local
    args ["install", "--global"] = install Global
    args ["uninstall"] = uninstall Repo
    args ["uninstall", "--local"] = uninstall Local
    args ["uninstall", "--global"] = uninstall Global
    args ["--version"] = putStrLn (showVersion version)
    args [b, o, t] = run b o t o
    args [b, o, t, p] = run b o t p
    args _ = putStr usage >> exitWith (ExitFailure 2)

usage :: String
usage = unlines
    [ "unity-merge " ++ showVersion version ++ ": a git merge driver for Unity scenes and prefabs"
    , ""
    , "  unity-merge install             use it in this repository (commit .gitattributes)"
    , "  unity-merge install --local     use it in this clone only, nothing to commit"
    , "  unity-merge install --global    use it in all your repositories"
    , "  unity-merge uninstall [--local | --global]  stop using it"
    , "  unity-merge BASE OURS THEIRS [PATH]  merge (what git runs)" ]

run :: FilePath -> FilePath -> FilePath -> String -> IO ()
run basePath oursPath theirsPath displayName =
    -- Files are bytes: read whole (we overwrite ours), whatever the locale.
    traverse B.readFile [basePath, oursPath, theirsPath] >>= texts where
        -- Merged without "\r", written back with ours' line endings. The
        -- test is made right away so the raw text is not kept until then.
        texts ts@[_, ours, _] = windows `seq` parsed (endings windows) (traverse (parseUnity . lf) ts)
            where windows = windowsEndings ours
        texts _ = error "unreachable"
        lf text
            | windowsEndings text = withoutCR text
            | otherwise = text
        endings True = withCR
        endings False = id
        -- Not a Unity YAML file: merge it as git would have without us.
        parsed _ (Left err) = hPutStrLn stderr ("unity-merge: " ++ displayName ++ ": " ++ err
            ++ ", using git's line merge") >> lineMerge
        -- The conflicts are counted before the file is opened: finding
        -- them reads the whole merged result, so a failure while merging
        -- can never leave a half-written file behind.
        parsed out (Right [base, ours, theirs]) = length conflicts `seq`
            write (map out (renderChunks merged)) >> done conflicts where
                (merged, conflicts) = mergeUnity base ours theirs
                done [] = exitSuccess
                done cs = hPutStrLn stderr ("unity-merge: " ++ displayName
                    ++ ": " ++ show (length cs) ++ " conflict(s)")
                    >> mapM_ (B.hPutStrLn stderr . B.append (B.pack "  ")) (report merged theirs cs)
                    >> exitWith (ExitFailure 1)
        parsed _ (Right _) = error "unreachable"
        write chunks = withBinaryFile oursPath WriteMode (\h -> mapM_ (B.hPut h) chunks)
        lineMerge = readProcessWithExitCode "git"
            ["merge-file", "-L", "ours", "-L", "base", "-L", "theirs", oursPath, basePath, theirsPath] ""
            >>= \(code, _, err) -> hPutStr stderr err >> exitWith (clean code)
        -- git merge-file exits with the number of conflicts.
        clean ExitSuccess = ExitSuccess
        clean _ = ExitFailure 1
