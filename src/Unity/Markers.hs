{-# LANGUAGE OverloadedStrings #-}
-- | The merged file with git-style conflict markers around each conflict
-- that has two versions to choose from:
--
-- > <<<<<<< your-branch (conflict 1)
-- >   m_Name: Hero
-- > =======
-- >   m_Name: Player 2
-- > >>>>>>> their-branch
--
-- Objects without conflicts are written as they are, without being copied
-- or cut into lines.
module Unity.Markers (withMarkers) where

import qualified Data.ByteString.Char8 as B
import Data.List (elemIndex, isPrefixOf, mapAccumL, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | The merged file in pieces, with markers; the line of each conflict (by
-- its number, from 1): its "<<<<<<<" line, or for conflicts without
-- markers the line of the field or object; and the conflicts a marked block
-- settles, so they need no entry of their own.
withMarkers :: (Line, Line) -> UnityFile -> UnityFile -> UnityFile -> [Conflict]
    -> ([B.ByteString], Map.Map Int Int, Set.Set Int)
withMarkers labels ours theirs merged conflicts = (concatMap text pieces, linesOf pieces, settled) where
    numbered = zip [1 :: Int ..] conflicts
    about = Map.fromListWith (flip (++)) [ (subject c, [(n, c)]) | (n, c) <- numbered ]
    -- Their version of the objects with a conflict, to place a field our branch removed.
    theirObjects = Map.fromList [ (objId o, o) | o <- fileObjects theirs, Map.member (objId o) about ]
    -- What each side needs back: theirs for our deletions, ours for theirs.
    groups = restoreGroups False ours theirs merged numbered ++ restoreGroups True theirs ours merged numbered
    moved = Set.fromList [ objId o | g <- groups, o <- added g ]
    inGroups = Set.fromList [ objId o | g <- groups, o <- restoredObjects g ]
    settled = Set.fromList [ n | (n, DanglingRef fid _ ref) <- numbered
                               , Set.member fid moved, Set.member ref inGroups ]
    -- Each group goes after the object it follows in its side (Nothing: at the end).
    after = Map.fromListWith (flip (++)) [ (follows g, [g]) | g <- groups ]
    blocks at = [ restoredBlock labels g | g <- Map.findWithDefault [] at after ]

    pieces = Plain (length (fileHeader merged)) [B.unlines (fileHeader merged)]
        : concat [ [ objectPiece labels theirObjects o (Map.lookup (objId o) about)
                   | Set.notMember (objId o) moved ] ++ blocks (Just (objId o))
                 | o <- fileObjects merged ]
        ++ blocks Nothing

-- | A piece of the output: plain text and its line count, or lines with
-- the line of each conflict in them.
data Piece = Plain Int [B.ByteString] | Marked [Line] [(Int, Int)]

text :: Piece -> [B.ByteString]
text (Plain _ chunks) = chunks
text (Marked ls _) = [B.unlines ls]

-- | The line of each conflict in the whole output (its first one).
linesOf :: [Piece] -> Map.Map Int Int
linesOf pieces = Map.fromListWith (\_ first -> first)
    [ (n, start + i) | (start, Marked _ at) <- zip (scanl (+) 1 (map size pieces)) pieces, (n, i) <- at ]
    where
        size (Plain n _) = n
        size (Marked ls _) = length ls

-- | An object: as it is, or with markers around its conflicts.
objectPiece :: (Line, Line) -> Map.Map FileId UnityObject -> UnityObject -> Maybe [(Int, Conflict)] -> Piece
objectPiece _ _ o Nothing = Plain (1 + B.count '\n' (objText o)) [B.snoc (objHeader o) '\n', objText o]
objectPiece labels theirObjects o (Just cs) = Marked ls (markers ls ++ others) where
    ls = foldl apply (allLines o) cs
    apply lines' (n, DeletedByThem _) = markerBlock labels n lines' []
    apply lines' (n, FieldConflict _ _ _ ours' theirs') = place ours' where
        -- Around our version of the field, or where their version goes.
        place (Just ols) | Just i <- findSub ols lines' =
            take i lines' ++ markerBlock labels n ols tls ++ drop (i + length ols) lines'
        place _ = take p lines' ++ markerBlock labels n [] tls ++ drop p lines'
        tls = fromMaybe [] theirs'
        p = insertAt tls lines'
    apply lines' _ = lines'
    -- A field our branch removed goes after the line before it in their
    -- version of the object, or at the end.
    insertAt tls lines' = fromMaybe (length lines')
        (Map.lookup (objId o) theirObjects >>= lineBefore tls . allLines >>= fmap (+ 1) . (`elemIndex` lines'))
    -- Conflicts without markers: the line of the field, or the object.
    others = [ (n, fromMaybe 0 (findField key ls)) | (n, DanglingRef _ key _) <- cs ]
        ++ [ (n, 0) | (n, StrayChild _ _) <- cs ]
    findField key = elemIndex True . map (B.isPrefixOf (key <> ":") . B.dropWhile (== ' '))

-- | Where each "<<<<<<< ... (conflict N)" line is.
markers :: [Line] -> [(Int, Int)]
markers ls = [ (n, i) | (i, l) <- zip [0 ..] ls, Just n <- [number' l] ] where
    number' l = B.stripPrefix "<<<<<<< " l >>= B.stripSuffix ")" . snd . B.breakSubstring "(conflict "
        >>= B.stripPrefix "(conflict " >>= fmap fst . B.readInt

markerBlock :: (Line, Line) -> Int -> [Line] -> [Line] -> [Line]
markerBlock (us, them) n ours' theirs' = ("<<<<<<< " <> us <> " (conflict " <> B.pack (show n) <> ")")
    : ours' ++ ["======="] ++ theirs' ++ [">>>>>>> " <> them]

-- | What one conflict brings back from one side, kept or deleted as a block.
data Group = Group
    { number :: Int
    , fromOurs :: Bool                   -- ^ our side of the block, or theirs
    , restoredObjects :: [UnityObject]   -- ^ in that side's order
    , added :: [UnityObject]             -- ^ that side's additions onto them, moved into the block
    , follows :: Maybe FileId            -- ^ the object it goes after
    }

restoredBlock :: (Line, Line) -> Group -> Piece
restoredBlock labels g = Marked (side (fromOurs g)) [(number g, 0)] where
    side True = markerBlock labels (number g) objs []
    side False = markerBlock labels (number g) [] objs
    objs = concatMap allLines (restoredObjects g ++ added g)

-- | One side's version of what the other side deleted comes back, with the
-- deleted parts that go with it (the objects it references, and the ones
-- that belong to it through m_PrefabInstance) and what that side added onto
-- it: keeping or deleting the block then gives a whole scene either way.
-- From theirs: what our branch deleted and their side of a field needs;
-- from either side: what a reference the result still has needs.
restoreGroups :: Bool -> UnityFile -> UnityFile -> UnityFile -> [(Int, Conflict)] -> [Group]
restoreGroups ourSide other source merged numbered =
    [ g | g@(Group _ _ (_ : _) _ _) <- snd (mapAccumL claim Set.empty seeded) ] where
    seeded = [ (n, s) | (n, c) <- numbered, s@(_ : _) <- [seeds c] ]
    seeds (DeletedByUs fid) | not ourSide = [fid]
    seeds (FieldConflict _ _ _ _ (Just tls)) | not ourSide = filter missing (refsOf tls)
    seeds (DanglingRef _ _ ref) = filter missing [ref]
    seeds _ = []

    claim taken (n, s) = (Set.unions [taken, g, Set.fromList (map objId extra)], Group n ourSide objs extra (anchor objs))
        where
            g = closure s (Set.fromList s) `Set.difference` taken
            objs = inOrder g
            extra = [ o | (o, rs) <- addedBySource, Set.notMember (objId o) taken, any (`Set.member` g) rs ]

    closure [] seen = seen
    closure (x : xs) seen = closure (new ++ xs) (foldr Set.insert seen new) where
        new = [ y | y <- linked x, Set.notMember y seen, missing y ]
    linked x = maybe [] (refsOf . objBody . snd) (Map.lookup x place) ++ Map.findWithDefault [] x parts

    -- The source side's objects by fileId, with their position.
    place = Map.fromList [ (objId o, (i, o)) | (i, o) <- zip [0 :: Int ..] (fileObjects source) ]
    inOrder g = Map.elems (Map.fromList [ p | fid <- Set.toList g, Just p <- [Map.lookup fid place] ])
    inMerged = Set.fromList (map objId (fileObjects merged))
    missing fid = Map.member fid place && Set.notMember fid inMerged
    parts = Map.fromListWith (++) [ (p, [objId o]) | o <- fileObjects source, missing (objId o)
                                  , p <- fieldRefs "m_PrefabInstance" o ]
    -- Objects the source side added (in the result, not in the other side), with
    -- their references; not those with markers of their own in place.
    inOther = Set.fromList (map objId (fileObjects other))
    withConflict = Set.fromList [ subject c | (_, c) <- numbered, marked c ]
    marked (FieldConflict {}) = True
    marked (DeletedByThem _) = True
    marked _ = False
    addedBySource = [ (o, Set.fromList (refsOf (objBody o))) | o <- fileObjects merged
                    , Set.notMember (objId o) inOther, Map.member (objId o) place
                    , Set.notMember (objId o) withConflict ]
    -- The nearest object before the first one in the source side that is in the result.
    anchor (first : _) = Map.findWithDefault Nothing (objId first) keptBefore
    anchor [] = Nothing
    keptBefore = Map.fromList (zip (map objId (fileObjects source)) (scanl kept Nothing (fileObjects source)))
    kept prev o
        | objId o `Set.member` inMerged = Just (objId o)
        | otherwise = prev

-- | Local references on lines without a guid.
refsOf :: [Line] -> [FileId]
refsOf ls = [ r | l <- ls, not ("guid:" `B.isInfixOf` l), r <- localRefs l ]

allLines :: UnityObject -> [Line]
allLines o = objHeader o : objBody o

-- | The line just before a list of lines inside another.
lineBefore :: [Line] -> [Line] -> Maybe Line
lineBefore xs ys = findSub xs ys >>= listToMaybe . reverse . (`take` ys)

-- | Where a list of lines appears inside another.
findSub :: [Line] -> [Line] -> Maybe Int
findSub [] _ = Nothing
findSub xs ys = elemIndex True (map (xs `isPrefixOf`) (tails ys))
