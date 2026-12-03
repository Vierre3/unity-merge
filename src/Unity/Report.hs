{-# LANGUAGE OverloadedStrings #-}
-- | Turning conflicts into text a person can act on: which object (type,
-- fileId and name), which field, and what each side wanted there.
module Unity.Report (report) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Char8 as B
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | Lines describing the conflicts of a merge. Objects are named from the
-- merged file, or from theirs for the ones the merge left out.
report :: UnityFile -> UnityFile -> [Conflict] -> [Line]
report merged theirs = concatMap describe where
    objects = Map.fromList [ (objId o, o) | f <- [theirs, merged], o <- fileObjects f ]

    describe (DeletedByUs fid) =
        [label fid <> ": deleted by us, changed by them (kept deleted)"]
    describe (DeletedByThem fid) =
        [label fid <> ": changed by us, deleted by them (kept ours)"]
    describe (DanglingRef fid key ref) =
        [label fid <> ": " <> title key <> " references missing object &" <> num ref]
    describe (StrayChild fid child) =
        [label fid <> ": lists " <> label child <> " as a child, but its m_Father is another object"]
    describe (FieldConflict fid key o t) =
        (label fid <> ": " <> title key <> " changed on both sides (kept ours)")
            : side "ours:" o t ++ side "theirs:" t o

    -- "Transform &301 (Player)": the type, the fileId and a name if any.
    label fid = maybe ("object &" <> num fid) named (Map.lookup fid objects) where
        named o = maybe "" (B.takeWhile (/= ':')) (listToMaybe (objBody o))
            <> " &" <> num fid <> maybe "" (\n -> " (" <> n <> ")") (name o)

    -- Its own m_Name, the one of the GameObject it is attached to, or the
    -- name a prefab instance overrides.
    name o = value "m_Name" o <|> (owner o >>= value "m_Name") <|> override o
    override o = listToMaybe [ v' | (p, v) <- zip (objBody o) (drop 1 (objBody o))
        , p == "      propertyPath: m_Name", Just v' <- [B.stripPrefix "      value: " v] ] >>= text
    owner o = listToMaybe (refsIn "m_GameObject" (fields o)) >>= (`Map.lookup` objects)
    value key o = lookup key (fields o) >>= listToMaybe
        >>= B.stripPrefix ("  " <> key <> ": ") >>= text
    text s
        | B.null s = Nothing
        | otherwise = Just s

    title "" = "header"
    title key = key

    -- What one side has in the field that the other side does not.
    side tag Nothing _ = ["  " <> tag <> " (removed)"]
    side tag (Just mine) other = ("  " <> tag) : map ("  " <>) (shown
        (filter (`Set.notMember` Set.fromList (fromMaybe [] other)) mine))
    shown [] = ["  (no line the other side lacks)"]
    shown ls = take limit ls
        ++ [ "  ... (+" <> num n <> " more lines)" | n <- [length ls - limit], n > 0 ]
    limit = 8 :: Int

    num :: Show a => a -> B.ByteString
    num = B.pack . show
