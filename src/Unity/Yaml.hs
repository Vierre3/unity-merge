{-# LANGUAGE OverloadedStrings #-}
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
-- without changing a byte. Lines are 'ByteString's: slices of the file as
-- read, so a large scene costs little more memory than its size.
module Unity.Yaml
    ( FileId
    , Line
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

import qualified Data.ByteString.Char8 as B

type FileId = Integer

-- | One line of a file, without its "\n".
type Line = B.ByteString

data UnityObject = UnityObject
    { objId     :: FileId
    , objHeader :: Line     -- ^ the full "--- !u!1 &123" line
    , objBody   :: [Line]   -- ^ every line until the next document
    } deriving (Eq, Show)

data UnityFile = UnityFile
    { fileHeader  :: [Line]         -- ^ lines before the first document
    , fileObjects :: [UnityObject]
    } deriving (Eq, Show)

-- | A top-level field of an object: its key and all of its lines.
type Field = (B.ByteString, [Line])

parseUnity :: B.ByteString -> Either String UnityFile
parseUnity src = checked (B.lines src) where
    -- Anything else (a binary asset, a Git LFS pointer...) is not ours to merge.
    checked (l : _) | not ("%YAML" `B.isPrefixOf` l) = Left "not a Unity YAML file"
    checked ls = (\(hdr, rest) -> UnityFile hdr <$> parseObjects rest)
        $ break isDocStart ls

parseObjects :: [Line] -> Either String [UnityObject]
parseObjects [] = Right []
parseObjects (h : ls) = headerId h >>= \fid -> (\(body, rest)
    -> (UnityObject fid h body :)
        <$> parseObjects rest) $ break isDocStart ls

isDocStart :: Line -> Bool
isDocStart = ("--- " `B.isPrefixOf`)

-- | "--- !u!1 &123 stripped" -> 123
headerId :: Line -> Either String FileId
headerId h = readWord (B.words h) where
    readWord (_ : _ : w : _)
        | Just ('&', n) <- B.uncons w, Just (i, rest) <- B.readInteger n, B.null rest = Right i
    readWord _ = Left ("bad document header: " ++ B.unpack h)

renderUnity :: UnityFile -> B.ByteString
renderUnity (UnityFile hdr objs) =
    B.unlines (hdr ++ concatMap (\o -> objHeader o : objBody o) objs)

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
fieldsAt :: Int -> [Line] -> [Field]
fieldsAt n = map named . cut (isFieldAt n) where
    named ls@(l : _) | isFieldAt n l = (B.takeWhile (/= ':') (B.drop n l), ls)
    named ls = ("", ls)

-- | Whether a line starts a field indented by exactly n spaces.
isFieldAt :: Int -> Line -> Bool
isFieldAt n l = starts (B.span (== ' ') l) where
    starts (pad, rest)
        | Just (c, _) <- B.uncons rest = B.length pad == n && c /= '-'
    starts _ = False

-- | Cut lines into groups, a new one starting at each line the test accepts.
cut :: (Line -> Bool) -> [Line] -> [[Line]]
cut _ [] = []
cut start (l : ls) = (\(own, rest) -> (l : own) : cut start rest) $ break start ls

-- | Whether a file uses Windows line endings ("\r\n"), judged on its first line.
windowsEndings :: B.ByteString -> Bool
windowsEndings = B.isSuffixOf "\r" . B.takeWhile (/= '\n')

-- | Files are merged without their "\r", so a side saved with the other
-- line endings still merges line by line; 'withCR' puts them back.
withoutCR :: B.ByteString -> B.ByteString
withoutCR = B.unlines . map dropCR . B.lines where
    dropCR l
        | "\r" `B.isSuffixOf` l = B.init l
        | otherwise = l

-- | Windows line endings on every line.
withCR :: B.ByteString -> B.ByteString
withCR = B.concat . map (<> "\r\n") . B.lines
