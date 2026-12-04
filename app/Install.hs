{-# LANGUAGE OverloadedStrings #-}
-- | Setting git up to use unity-merge, and undoing it: the merge driver in
-- git's config, and the file patterns that use it in a gitattributes file.
--
-- For one repository (the default), the config is the repository's own and
-- the patterns go in its .gitattributes, to be committed for the team. With
-- --local, the patterns go in .git/info/attributes instead: this clone only,
-- nothing to commit. With --global, both are the user's, and every
-- repository uses the driver.
module Install (Scope (..), install, uninstall) where

import qualified Data.ByteString.Char8 as B
import System.Directory (createDirectoryIfMissing, doesFileExist, getHomeDirectory)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)

data Scope = Repo | Local | Global

-- | The files git hands to unity-merge.
patterns :: [B.ByteString]
patterns = [ "*." <> ext <> " merge=unityyaml" | ext <- ["unity", "prefab", "asset"] ]

install :: Scope -> IO ()
install scope = attributesFile scope >>= \file -> getExecutablePath >>= \exe ->
    gitConfig scope ["merge.unityyaml.name", "Unity YAML merge (unity-merge)"]
    >> gitConfig scope ["merge.unityyaml.driver", command exe]
    >> editLines file (\ls -> ls ++ filter (`notElem` map trimCR ls) patterns)
    >> putStr (unlines (done scope file exe)) where
        -- The full path, so it works whatever the PATH of the program that
        -- runs git; forward slashes and quotes, for git's shell on Windows.
        -- %X and %Y: the branch names, for the conflict report.
        command exe = "\"" ++ map slash exe ++ "\" %O %A %B %P %S %X %Y"
        slash '\\' = '/'
        slash c = c
        done Repo file exe =
            [ "unity-merge is set up for this repository (" ++ exe ++ ")."
            , "Commit " ++ file ++ " so the team merges the same files;"
            , "each teammate runs `unity-merge install` once in their clone." ]
        done Local file exe =
            [ "unity-merge is set up for this clone only (" ++ exe ++ "):"
            , "nothing to commit, the file patterns are in " ++ file ++ "." ]
        done Global file exe =
            [ "unity-merge is set up for all your repositories (" ++ exe ++ ")."
            , "File patterns are in " ++ file ++ "." ]

uninstall :: Scope -> IO ()
uninstall scope = attributesFile scope >>= \file ->
    readProcessWithExitCode "git" ("config" : flag scope ++ ["--remove-section", "merge.unityyaml"]) ""
    >> editLines file (filter ((`notElem` patterns) . trimCR))
    >> putStrLn ("unity-merge is no longer used here; git merges these files line by line again ("
        ++ file ++ " updated).")

-- | Set a value in git's config, or stop with git's message.
gitConfig :: Scope -> [String] -> IO ()
gitConfig scope args = readProcessWithExitCode "git" ("config" : flag scope ++ args) "" >>= checked where
    checked (ExitSuccess, _, _) = pure ()
    checked (_, _, err) = failWith ("git config failed: " ++ err)

flag :: Scope -> [String]
flag Global = ["--global"]
flag _ = ["--local"]

-- | Where the file patterns go: the repository's .gitattributes, or the
-- user's attributes file (core.attributesFile, else git's default one).
attributesFile :: Scope -> IO FilePath
attributesFile Repo = readProcessWithExitCode "git" ["rev-parse", "--show-toplevel"] "" >>= root where
    root (ExitSuccess, out, _) = pure (takeWhile (`notElem` ("\r\n" :: String)) out </> ".gitattributes")
    root _ = failWith "not inside a git repository (use --global to set up all repositories)"
attributesFile Local = readProcessWithExitCode "git" ["rev-parse", "--path-format=absolute", "--git-path", "info/attributes"] ""
    >>= found where
        found (ExitSuccess, out, _) = pure (takeWhile (`notElem` ("\r\n" :: String)) out)
        found _ = failWith "not inside a git repository (use --global to set up all repositories)"
attributesFile Global = readProcessWithExitCode "git" ["config", "--global", "--get", "core.attributesFile"] ""
    >>= configured where
        configured (ExitSuccess, out, _) | path@(_ : _) <- takeWhile (`notElem` ("\r\n" :: String)) out =
            expand path
        configured _ = lookupEnv "XDG_CONFIG_HOME" >>= maybe
            ((</> ".config" </> "git" </> "attributes") <$> getHomeDirectory)
            (pure . (</> "git" </> "attributes"))
        expand ('~' : '/' : rest) = (</> rest) <$> getHomeDirectory
        expand path = pure path

-- | Rewrite a file's lines, creating it (and its folder) if needed.
editLines :: FilePath -> ([B.ByteString] -> [B.ByteString]) -> IO ()
editLines file edit = doesFileExist file >>= \exists ->
    (if exists then B.readFile file else pure "") >>= change . B.lines where
        -- Written only when a line changes.
        change ls
            | edit ls == ls = pure ()
            | otherwise = createDirectoryIfMissing True (takeDirectory file)
                >> B.writeFile file (B.unlines (edit ls))

-- | A line without the "\r" of Windows line endings.
trimCR :: B.ByteString -> B.ByteString
trimCR l
    | "\r" `B.isSuffixOf` l = B.init l
    | otherwise = l

failWith :: String -> IO a
failWith msg = hPutStrLn stderr ("unity-merge: " ++ msg) >> exitWith (ExitFailure 2)
