-- | Git merge driver entry point.
--
-- Git calls:  unity-merge %O %A %B %P
--   %O = base (common ancestor), %A = ours, %B = theirs, %P = path in repo.
-- We must write the result into %A and exit 0 if clean, non-zero on conflict.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..), exitSuccess)
import System.IO (IOMode (..), hGetContents', hPutStr, hPutStrLn, hSetBinaryMode, stderr, withBinaryFile)
import Unity.Merge
import Unity.Report
import Unity.Yaml

main :: IO ()
main = hSetBinaryMode stderr True >> getArgs >>= args where
    args [b, o, t] = run b o t o
    args [b, o, t, p] = run b o t p
    args _ = error2 "usage: unity-merge BASE OURS THEIRS [PATH]"

run :: FilePath -> FilePath -> FilePath -> String -> IO ()
run basePath oursPath theirsPath displayName =
    traverse readBytes [basePath, oursPath, theirsPath] >>= texts where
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
        -- Not a Unity YAML file we understand: let git treat it as a conflict.
        parsed _ (Left err) = error2 ("unity-merge: " ++ displayName ++ ": " ++ err)
        -- The conflicts are counted before the file is opened: finding
        -- them reads the whole merged result, so a failure while merging
        -- can never leave a half-written file behind.
        parsed out (Right [base, ours, theirs]) = length conflicts `seq`
            writeBytes oursPath (out (renderUnity merged)) >> done conflicts where
                (merged, conflicts) = mergeUnity base ours theirs
                done [] = exitSuccess
                done cs = hPutStrLn stderr ("unity-merge: " ++ displayName
                    ++ ": " ++ show (length cs) ++ " conflict(s)")
                    >> mapM_ (hPutStrLn stderr . ("  " ++)) (report merged theirs cs)
                    >> exitWith (ExitFailure 1)
        parsed _ (Right _) = error "unreachable"

error2 :: String -> IO ()
error2 err = hPutStrLn stderr err >> exitWith (ExitFailure 2)

-- | Files are read and written byte for byte, whatever the locale git runs
-- us with: every character we look at is ASCII, the rest must come out as
-- it came in. The read is strict because we overwrite oursPath afterwards.
readBytes :: FilePath -> IO String
readBytes path = withBinaryFile path ReadMode hGetContents'

writeBytes :: FilePath -> String -> IO ()
writeBytes path text = withBinaryFile path WriteMode (`hPutStr` text)
