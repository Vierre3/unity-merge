{-# LANGUAGE OverloadedStrings #-}
-- | Conflicts as text a person can act on: one numbered entry each, with
-- the object's name, its line in the merged file, what it was before and
-- on each branch, and what was kept.
module Unity.Report (report) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Char8 as B
import Data.List (findIndex)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | The report of a merge: the names of our branch and theirs, then base,
-- ours, theirs and the merged file.
report :: (Line, Line) -> UnityFile -> UnityFile -> UnityFile -> UnityFile -> [Conflict] -> [Line]
report (us, them) base ours theirs merged conflicts = concat (zipWith describe [1 :: Int ..] conflicts) where
    index f = Map.fromList [ (objId o, o) | o <- fileObjects f ]
    (inBase, inOurs, inTheirs, inMerged) = (index base, index ours, index theirs, index merged)
    -- Any version of an object, to name it.
    find fid = Map.lookup fid inMerged <|> Map.lookup fid inTheirs
        <|> Map.lookup fid inOurs <|> Map.lookup fid inBase
    -- The number of each deletion conflict, to point back to it.
    deletions = Map.fromList [ (fid, n) | (n, DeletedByUs fid) <- zip [1 :: Int ..] conflicts ]

    describe n (DeletedByUs fid) = heading n fid Nothing
        [ "deleted on " <> us <> ", changed on " <> them <> ": kept deleted"
        , "(to keep it, bring it back in Unity, or take " <> them <> "'s whole file, see below)" ]
    describe n (DeletedByThem fid) = heading n fid (lineOf fid)
        [ "deleted on " <> them <> ", changed on " <> us <> ": kept " <> us <> "'s version" ]
    describe n (StrayChild fid child) = heading n fid (lineOf fid)
        [ "lists " <> label child <> " as a child, but its m_Father is another"
        , "object: " <> us <> " and " <> them <> " both moved it. Set its parent again in Unity." ]
    describe n (DanglingRef fid key ref) = heading n fid (fieldLine fid key)
        [ key <> " points to &" <> num ref <> ", which is not in the file: " <> lost ref ]
    describe n (FieldConflict fid path b o t) = heading n fid (fieldLine fid path)
        ( (path <> ": changed on both branches, kept " <> us <> "'s version")
        : versions path [("before", b), (us, o), (them, t)] )

    -- "2. Docking Button (PrefabInstance &2024051349), line 812"
    heading :: Int -> FileId -> Maybe Int -> [Line] -> [Line]
    heading n fid at body = (num n <> ". " <> label fid <> maybe "" ((", line " <>) . num) at)
        : map ("   " <>) body

    -- Who removed a referenced object, and the deletion it comes from.
    lost ref
        | Map.member ref inBase && Map.notMember ref inOurs = us <> " deleted it" <> seeAlso ref
        | Map.member ref inBase && Map.notMember ref inTheirs = them <> " deleted it" <> seeAlso ref
        | otherwise = "neither branch has it"
    seeAlso ref = maybe "" (\n -> " (see " <> num n <> ")")
        (Map.lookup ref deletions <|> (prefabOf ref >>= (`Map.lookup` deletions)))
    prefabOf ref = find ref >>= listToMaybe . refsIn "m_PrefabInstance" . fields

    -- Each version's lines, without the lines every existing version shares.
    versions path vs = concatMap side vs where
        common = shared [ Set.fromList ls | (_, Just ls) <- vs ]
        shared [] = Set.empty
        shared sets = foldr1 Set.intersection sets
        side (tag, Nothing) = [pad (tag <> ":") <> removed]
        side (tag, Just ls) = case filter (`Set.notMember` common) ls of
            [] -> [pad (tag <> ":") <> "(same as the others)"]
            l : rest -> (pad (tag <> ":") <> trim l) : map ((pad "" <>) . trim) (take 7 rest)
                ++ [ pad "" <> "... (+" <> num (length rest - 7) <> " lines)" | length rest > 7 ]
        removed
            | "override of " `B.isPrefixOf` path = "(no override: uses the prefab's value)"
            | otherwise = "(removed)"
        pad tag = "  " <> tag <> B.replicate (width - B.length tag) ' '
        width = 3 + maximum (map (B.length . fst) vs)   -- name, ":" and two spaces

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

    -- Line numbers in the merged file: an object's header, or one of its fields.
    starts = Map.fromList (zip (map objId objs)
        (scanl (+) (length (fileHeader merged) + 1) (map ((+ 1) . length . objBody) objs)))
        where objs = fileObjects merged
    lineOf fid = Map.lookup fid starts
    fieldLine fid path = ((+) <$> lineOf fid <*> (Map.lookup fid inMerged >>= at))
        <|> lineOf fid where
            at o = (+ 1) <$> findIndex (matches . trim) (objBody o)
            matches l = maybe (B.isPrefixOf (B.takeWhileEnd (/= '.') path <> ":") l)
                (\p -> l == "propertyPath: " <> p) (B.stripPrefix "override of " path)

    trim = B.dropWhile (== ' ')
    num :: Show a => a -> B.ByteString
    num = B.pack . show
