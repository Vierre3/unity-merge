{-# LANGUAGE OverloadedStrings #-}
-- | Conflicts as text a person can act on: one numbered entry each, with
-- the object's name, its line in the file, what it was before and on each
-- branch, and what to do.
module Unity.Report (report) where

import Control.Applicative ((<|>))
import qualified Data.ByteString.Char8 as B
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | The report of a merge: the names of our branch and theirs, the line of
-- each conflict in the written file, base, ours, theirs and the result, and
-- the numbered conflicts to describe.
report :: (Line, Line) -> Map.Map Int Int -> UnityFile -> UnityFile -> UnityFile -> UnityFile
    -> [(Int, Conflict)] -> [Line]
report (us, them) lineOf base ours theirs merged numbered = concatMap (uncurry describe) numbered where
    index f = Map.fromList [ (objId o, o) | o <- fileObjects f ]
    (inBase, inOurs, inTheirs, inMerged) = (index base, index ours, index theirs, index merged)
    -- Any version of an object, to name it.
    find fid = Map.lookup fid inMerged <|> Map.lookup fid inTheirs
        <|> Map.lookup fid inOurs <|> Map.lookup fid inBase
    -- The number of each deletion conflict, to point back to it.
    deletions = Map.fromList [ (fid, n) | (n, DeletedByUs fid) <- numbered ]

    describe n (DeletedByUs fid) = heading n fid
        [ "deleted on " <> us <> ", changed on " <> them <> ": " <> them <> "'s version is between the"
        , "markers. Keep it to bring it back, or delete the whole block to keep it deleted." ]
    describe n (DeletedByThem fid) = heading n fid
        [ "deleted on " <> them <> ", changed on " <> us <> ": " <> us <> "'s version is between the"
        , "markers. Keep it, or delete the whole block to delete it." ]
    describe n (StrayChild fid child) = heading n fid
        [ "lists " <> label child <> " as a child, but its m_Father is another"
        , "object: " <> us <> " and " <> them <> " both moved it. Set its parent again in Unity." ]
    describe n (DanglingRef fid key ref) = heading n fid
        [ key <> " points to &" <> num ref <> ", which is not in the file: " <> lost ref ]
    describe n (FieldConflict fid path b o t) = heading n fid
        ( (path <> ": changed on both branches, both versions are between the markers")
        : versions path [("before", b), (us, o), (them, t)] )

    -- "2. Docking Button (PrefabInstance &2024051349), line 812"
    heading n fid body = (num n <> ". " <> label fid <> maybe "" ((", line " <>) . num) (Map.lookup n lineOf))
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

    trim = B.dropWhile (== ' ')
    num :: Show a => a -> B.ByteString
    num = B.pack . show
