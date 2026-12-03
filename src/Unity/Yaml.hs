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
-- by its fileId. We keep the body as raw lines for now: that is enough for
-- an object-level merge, and rendering gives back the exact original text.
module Unity.Yaml
    ( FileId
    , UnityObject (..)
    , UnityFile (..)
    , parseUnity
    , renderUnity
    ) where

import Data.List (isPrefixOf)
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

parseUnity :: String -> Either String UnityFile
parseUnity src = (\(hdr, rest) -> UnityFile hdr <$> parseObjects rest)
    $ break isDocStart (lines src)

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
