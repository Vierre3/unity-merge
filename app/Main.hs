-- | Git merge driver entry point, and its setup commands.
--
-- Git calls:  unity-merge %O %A %B %P
--   %O = base (common ancestor), %A = ours, %B = theirs, %P = path in repo.
-- We must write the result into %A and exit 0 if clean, non-zero on conflict.
module Main (main) where

import qualified Data.ByteString.Char8 as B
import qualified Data.Set as Set
import Data.Version (showVersion)
import Install
import Paths_unity_merge (version)
import System.Environment (getArgs)
import System.Exit (exitWith, ExitCode (..), exitSuccess)
import System.IO (IOMode (..), hPutStr, hPutStrLn, hSetBinaryMode, stderr, withBinaryFile)
import System.Process (readProcessWithExitCode)
import Unity.Markers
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
    args [b, o, t] = run b o t o Nothing
    args [b, o, t, p] = run b o t p Nothing
    args [b, o, t, p, _, x, y] = run b o t p (Just (x, y))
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

-- | Merge; the labels git gives for our side and theirs name the branches.
run :: FilePath -> FilePath -> FilePath -> String -> Maybe (String, String) -> IO ()
run basePath oursPath theirsPath displayName labels =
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
        parsed out (Right [base, ours, theirs]) = length conflicts `seq` done conflicts where
                (merged, conflicts) = mergeUnity base ours theirs
                done [] = write (map out (renderChunks merged)) >> exitSuccess
                done cs = branches labels >>= \(us, them) ->
                    let names = (B.pack us, B.pack them)
                        (chunks, lines', settled) = withMarkers names ours theirs merged cs
                        shown = [ nc | nc@(n, _) <- zip [1 ..] cs, Set.notMember n settled ]
                    in write (map out chunks)
                    >> hPutStr stderr (intro (length shown) us them)
                    >> mapM_ (B.hPutStrLn stderr . B.append (B.pack "  "))
                        (report names lines' base ours theirs merged shown)
                    >> hPutStr stderr (outro us them)
                    >> exitWith (ExitFailure 1)
                intro n us them = unlines (
                    [ "unity-merge: " ++ displayName ++ ": " ++ show n ++ " conflict" ++ ['s' | n > 1]
                        ++ " between " ++ us ++ " and " ++ them ++ "."
                    , "  Each one with two versions is marked in the file: <<<<<<< " ++ us ++ " (conflict N),"
                    , "  then =======, then >>>>>>> " ++ them ++ ". Keep the lines you want and delete the"
                    , "  marker lines; Unity can't open the file until no marker is left." ]
                    ++ [ "  Your branch is the one you are on; their branch is the one merged in."
                       | labels == Nothing ])
                outro us them = unlines
                    [ "  When the file is right:  git add " ++ file
                    , "  To take " ++ them ++ "'s whole file:  git checkout --theirs -- " ++ file
                        ++ " && git add " ++ file
                    , "  To keep " ++ us ++ "'s whole file:  git checkout --ours -- " ++ file
                        ++ " && git add " ++ file ]
                file = quoted displayName
        parsed _ (Right _) = error "unreachable"
        -- Our side is labelled HEAD: name the branch it is on, if any.
        branches Nothing = pure ("your branch", "their branch")
        branches (Just (x, y)) = current x >>= \us -> pure (us, y)
        current "HEAD" = readProcessWithExitCode "git" ["symbolic-ref", "--short", "-q", "HEAD"] ""
            >>= \(code, out, _) -> pure (named code (takeWhile (/= '\n') out))
        current x = pure x
        named ExitSuccess name@(_ : _) = name
        named _ _ = "HEAD"
        write chunks = withBinaryFile oursPath WriteMode (\h -> mapM_ (B.hPut h) chunks)
        lineMerge = readProcessWithExitCode "git"
            ["merge-file", "-L", "ours", "-L", "base", "-L", "theirs", oursPath, basePath, theirsPath] ""
            >>= \(code, _, err) -> hPutStr stderr err >> exitWith (clean code)
        -- git merge-file exits with the number of conflicts.
        clean ExitSuccess = ExitSuccess
        clean _ = ExitFailure 1

-- | A path as it can be pasted in a shell.
quoted :: String -> String
quoted path
    | any (`elem` (" '\"$&|;()<>*?[]{}!#~`\\" :: String)) path = "'" ++ concatMap quote path ++ "'"
    | otherwise = path
    where
        quote '\'' = "'\\''"
        quote c = [c]
