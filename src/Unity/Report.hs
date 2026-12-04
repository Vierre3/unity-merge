{-# LANGUAGE OverloadedStrings #-}
-- | Conflicts as short entries: what the object is, where it is in the file,
-- and what happened to it on each branch.
module Unity.Report (report) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Char8 as B
import Data.Foldable (asum)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | The report of a merge: how to style text (an ANSI code, or nothing:
-- "1" bold, "31" red for the branch that deleted, "32" green for the one that
-- changed, "33" yellow for what both changed), the names of our
-- branch and theirs, the line of each conflict in the written file, base,
-- ours, theirs and the result, and the numbered conflicts.
report :: (Line -> Line -> Line) -> (Line, Line) -> Map.Map Int Int -> UnityFile -> UnityFile -> UnityFile
    -> UnityFile -> [(Int, Conflict)] -> [Line]
report paint (us, them) lineOf base ours theirs merged numbered =
    concat [ describe n c | (n, c) <- numbered ] where
    describe n (DeletedByUs fid) = heading n fid (deleted us <> ", " <> changed them)
    describe n (DeletedByThem fid) = heading n fid (deleted them <> ", " <> changed us)
    describe n (FieldConflict fid path _ _ _) = heading n fid (paint "33" path <> " changed on both branches")
    describe n (DanglingRef fid key ref) = heading n fid (key <> " points to missing &" <> num ref <> lost ref)
    describe n (StrayChild fid child) =
        heading n fid ("lists " <> label child <> ", whose m_Father is another object (moved on both branches)")

    -- "2. Docking Button (PrefabInstance &2024051349), line 812"
    heading n fid what =
        [ paint "1" (num n <> ". " <> label fid) <> maybe "" ((", line " <>) . num) (Map.lookup n lineOf)
        , "   " <> what ]

    deleted branch = "deleted on " <> paint "31" branch
    changed branch = "changed on " <> paint "32" branch

    -- Who removed a referenced object, and the deletion conflict it comes from.
    lost ref
        | Map.member ref inBase && Map.notMember ref inOurs = ", " <> deleted us <> seeAlso ref
        | Map.member ref inBase && Map.notMember ref inTheirs = ", " <> deleted them <> seeAlso ref
        | otherwise = ""
    seeAlso ref = maybe "" (\n -> " (see " <> num n <> ")")
        (Map.lookup ref deletions <|> (find ref >>= listToMaybe . refsIn "m_PrefabInstance" . fields
                                         >>= (`Map.lookup` deletions)))
    deletions = Map.fromList [ (fid, n) | (n, DeletedByUs fid) <- numbered ]

    -- Only the objects the conflicts mention are looked up, in two passes:
    -- those objects, then the GameObjects they belong to (for their names).
    (inMerged, inTheirs, inOurs, inBase) = (picked wanted merged, picked wanted theirs, picked wanted ours, picked wanted base)
    found = Map.unions [inMerged, inTheirs, inOurs, inBase]
    owners = Set.fromList [ g | o <- Map.elems found, g <- take 1 (refsIn "m_GameObject" (fields o)) ]
    foundOwners = Map.unions [ picked (owners `Set.difference` wanted) f | f <- [merged, theirs, ours, base] ]
    find fid = asum [Map.lookup fid found, Map.lookup fid foundOwners]
    wanted = Set.fromList (concat [ subject c : mentioned c | (_, c) <- numbered ])
    mentioned (DanglingRef _ _ ref) = [ref]
    mentioned (StrayChild _ child) = [child]
    mentioned _ = []

    -- "Docking Button (PrefabInstance &2024051349)", or the type and fileId.
    label fid = maybe ("object &" <> num fid) named (find fid) where
        named o = maybe kind (\n -> n <> " (" <> kind <> ")") (name o) where
            kind = maybe "" (B.takeWhile (/= ':')) (listToMaybe (objBody o)) <> " &" <> num fid

    -- Its own m_Name, its GameObject's, an overridden one, or its script's class.
    name o = value "m_Name" o <|> (owner o >>= value "m_Name") <|> override o <|> script o
    override o = listToMaybe [ v' | (p, v) <- zip (objBody o) (drop 1 (objBody o))
        , p == "      propertyPath: m_Name", Just v' <- [B.stripPrefix "      value: " v] ] >>= text
    owner o = listToMaybe (refsIn "m_GameObject" (fields o)) >>= find
    value key o = lookup key (fields o) >>= listToMaybe
        >>= B.stripPrefix ("  " <> key <> ": ") >>= text
    script o = value "m_EditorClassIdentifier" o >>= text . B.takeWhileEnd (/= ':')
    text s
        | B.null s = Nothing
        | otherwise = Just s

    num :: Show a => a -> B.ByteString
    num = B.pack . show

-- | The objects of a file whose fileId is in the set.
picked :: Set.Set FileId -> UnityFile -> Map.Map FileId UnityObject
picked ids f = Map.fromList [ (objId o, o) | o <- fileObjects f, Set.member (objId o) ids ]
