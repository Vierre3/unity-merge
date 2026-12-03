-- | Parsing and rendering of Unity's YAML scene/prefab format.
--
-- A Unity file is a small header followed by a list of documents:
--
-- > %YAML 1.1
-- > %TAG !u! tag:unity3d.com,2011:
-- > --- !u!1 &123456789
-- > GameObject:
-- >   m_Name: Player
--
-- Each document starts with @--- !u!<classId> &<fileId>@ and is identified
-- by its fileId. We keep the body as raw lines, so rendering gives back the
-- exact original text; 'fields' cuts an object into its top-level fields
-- without changing a character.
module Unity.Yaml
    ( FileId
    , UnityObject (..)
    , UnityFile (..)
    , Field
    , parseUnity
    , renderUnity
    , fields
    , fromFields
    , fieldsAt
    , isFieldAt
    , cut
    , windowsEndings
    , withoutCR
    , withCR
    ) where

import Data.List (isPrefixOf, isSuffixOf)
import Text.Read (readMaybe)

type FileId = Integer

data UnityObject = UnityObject
    { objId     :: FileId
    , objHeader :: String    -- ^ the full "--- !u!1 &123" line
    , objBody   :: [String]  -- ^ every line until the next document
    } deriving (Eq, Show)

data UnityFile = UnityFile
    { fileHeader  :: [String]       -- ^ lines before the first document
    , fileObjects :: [UnityObject]
    } deriving (Eq, Show)

-- | A top-level field of an object: its key and all of its lines.
type Field = (String, [String])

parseUnity :: String -> Either String UnityFile
parseUnity src = checked (lines src) where
    -- Anything else (a binary asset, a Git LFS pointer...) is not ours to merge.
    checked (l : _) | not ("%YAML" `isPrefixOf` l) = Left "not a Unity YAML file"
    checked ls = (\(hdr, rest) -> UnityFile hdr <$> parseObjects rest)
        $ break isDocStart ls

parseObjects :: [String] -> Either String [UnityObject]
parseObjects [] = Right []
parseObjects (h : ls) = headerId h >>= \fid -> (\(body, rest)
    -> (UnityObject fid h body :)
        <$> parseObjects rest) $ break isDocStart ls

isDocStart :: String -> Bool
isDocStart = ("--- " `isPrefixOf`)

-- | "--- !u!1 &123 stripped" -> 123
headerId :: String -> Either String FileId
headerId h = readWord $ words h where
    readWord (_ : _ : ('&' : n) : _) | Just i <- readMaybe n = Right i
    readWord _ = Left ("bad document header: " ++ h)

renderUnity :: UnityFile -> String
renderUnity (UnityFile hdr objs) =
    unlines (hdr ++ concatMap (\o -> objHeader o : objBody o) objs)

-- | Cut an object into its top-level fields. The lines before the first
-- field (the "--- ..." header and the "GameObject:" line) get the key "".
fields :: UnityObject -> [Field]
fields o = fieldsAt 2 (objHeader o : objBody o)

-- | Inverse of 'fields'.
fromFields :: FileId -> [Field] -> UnityObject
fromFields fid = build . concatMap snd where
    build (h : body) = UnityObject fid h body
    build [] = UnityObject fid "" []

-- | Cut lines into the fields that start at the given indentation; deeper
-- lines and "- " list items belong to the field above them.
fieldsAt :: Int -> [String] -> [Field]
fieldsAt n = map named . cut (isFieldAt n) where
    named ls@(l : _) | isFieldAt n l = (takeWhile (/= ':') (drop n l), ls)
    named ls = ("", ls)

-- | Whether a line starts a field indented by exactly n spaces.
isFieldAt :: Int -> String -> Bool
isFieldAt n l = starts (span (== ' ') l) where
    starts (pad, c : _) = length pad == n && c /= '-'
    starts _ = False

-- | Cut lines into groups, a new one starting at each line the test accepts.
cut :: (String -> Bool) -> [String] -> [[String]]
cut _ [] = []
cut start (l : ls) = (\(own, rest) -> (l : own) : cut start rest) $ break start ls

-- | Whether a file uses Windows line endings ("\r\n"), judged on its first line.
windowsEndings :: String -> Bool
windowsEndings = isSuffixOf "\r" . takeWhile (/= '\n')

-- | Files are merged without their "\r", so a side saved with the other
-- line endings still merges line by line; 'withCR' puts them back.
withoutCR :: String -> String
withoutCR = unlines . map dropCR . lines where
    dropCR l
        | "\r" `isSuffixOf` l = init l
        | otherwise = l

-- | Windows line endings on every line.
withCR :: String -> String
withCR = concatMap (++ "\r\n") . lines
