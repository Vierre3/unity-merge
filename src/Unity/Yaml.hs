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
-- without changing a byte. An object's body is one slice of the file as
-- read, cut into lines only when something needs them (an object both
-- sides changed, a check), so a large scene costs little more memory than
-- its size.
module Unity.Yaml
    ( FileId
    , Line
    , UnityObject (objId, objHeader, objText)
    , object
    , objBody
    , UnityFile (..)
    , Field
    , parseUnity
    , renderUnity
    , renderChunks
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
    , objHeader :: Line           -- ^ the full "--- !u!1 &123" line
    , objText   :: B.ByteString   -- ^ every line until the next document, each ending in "\n"
    } deriving (Eq, Show)

-- | An object made from its header and body lines.
object :: FileId -> Line -> [Line] -> UnityObject
object fid h body = UnityObject fid h (B.unlines body)

-- | The body lines of an object.
objBody :: UnityObject -> [Line]
objBody = B.lines . objText

data UnityFile = UnityFile
    { fileHeader  :: [Line]         -- ^ lines before the first document
    , fileObjects :: [UnityObject]
    } deriving (Eq, Show)

-- | A top-level field of an object: its key and all of its lines.
type Field = (B.ByteString, [Line])

parseUnity :: B.ByteString -> Either String UnityFile
parseUnity src
    -- Anything else (a binary asset, a Git LFS pointer...) is not ours to merge.
    | not ("%YAML" `B.isPrefixOf` src) = Left "not a Unity YAML file"
    | otherwise = (\(hdr, docs) -> UnityFile (B.lines hdr) <$> parseObjects docs) (nextDoc src)

parseObjects :: B.ByteString -> Either String [UnityObject]
parseObjects s
    | B.null s = Right []
    | otherwise = headerId h >>= \fid -> (\(body, rest) ->
        (UnityObject fid h (ended body) :) <$> parseObjects rest) (nextDoc (B.drop 1 afterHeader))
    where
        (h, afterHeader) = B.break (== '\n') s
        -- Only the last object can miss its final "\n"; give it one.
        ended t
            | B.null t || B.last t == '\n' = t
            | otherwise = B.snoc t '\n'

-- | Split before the first line that starts a document ("--- ").
nextDoc :: B.ByteString -> (B.ByteString, B.ByteString)
nextDoc s
    | "--- " `B.isPrefixOf` s = ("", s)
    | otherwise = B.splitAt (B.length (fst (B.breakSubstring "\n--- " s)) + 1) s

-- | "--- !u!1 &123 stripped" -> 123
headerId :: Line -> Either String FileId
headerId h = readWord (B.words h) where
    readWord (_ : _ : w : _)
        | Just ('&', n) <- B.uncons w, Just (i, rest) <- B.readInteger n, B.null rest = Right i
    readWord _ = Left ("bad document header: " ++ B.unpack h)

renderUnity :: UnityFile -> B.ByteString
renderUnity = B.concat . renderChunks

-- | The text of a file in pieces that each end with a "\n", to write it
-- without first copying it all into one block.
renderChunks :: UnityFile -> [B.ByteString]
renderChunks (UnityFile hdr objs) =
    B.unlines hdr : concatMap (\o -> [B.snoc (objHeader o) '\n', objText o]) objs

-- | Cut an object into its top-level fields. The lines before the first
-- field (the "--- ..." header and the "GameObject:" line) get the key "".
fields :: UnityObject -> [Field]
fields o = fieldsAt 2 (objHeader o : objBody o)

-- | Inverse of 'fields'.
fromFields :: FileId -> [Field] -> UnityObject
fromFields fid = build . concatMap snd where
    build (h : body) = object fid h body
    build [] = object fid "" []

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
