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
-- Objects without conflicts are written as they are, without being cut
-- into lines.
module Unity.Markers (withMarkers) where

import qualified Data.ByteString.Char8 as B
import Data.List (isPrefixOf, mapAccumL, tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Unity.Merge
import Unity.Yaml

-- | The merged file in pieces, with markers; the line of each conflict (by
-- its number in the list, from 1): its "<<<<<<<" line, or for conflicts
-- without markers the line of the field or object; and the conflicts that
-- a marked block settles, so they need no entry of their own.
withMarkers :: (Line, Line) -> UnityFile -> UnityFile -> UnityFile -> [Conflict]
    -> ([B.ByteString], Map.Map Int Int, Set.Set Int)
withMarkers (us, them) ours theirs merged conflicts = (map fst pieces, lineMap, settled) where
    numbered = zip [1 :: Int ..] conflicts
    about = Map.fromListWith (flip (++)) [ (subject c, [(n, c)]) | (n, c) <- numbered ]
    theirObjects = Map.fromList [ (objId o, o) | o <- fileObjects theirs ]
    inMerged = Set.fromList (map objId (fileObjects merged))

    -- Their version of what our branch deleted goes back in, after the
    -- object before it in theirs that is in the result (or at the end),
    -- with the deleted parts that go with it (the objects of theirs it
    -- references, and the ones that belong to it through m_PrefabInstance)
    -- and what their branch added onto it: keeping or deleting the block
    -- then gives a whole scene either way. Their side of a field gets the
    -- same, in a block of the same number, for the objects it needs.
    restored = Map.fromListWith (flip (++))
        [ (anchor first, [(n, objs ++ extra)]) | (n, objs@(first : _), extra) <- groups ]
    groups = snd (mapAccumL claim Set.empty [ (n, s) | (n, c) <- numbered, s@(_ : _) <- [seeds c] ])
    seeds (DeletedByUs fid) = [fid]
    seeds (FieldConflict _ _ _ _ (Just tls)) =
        [ r | l <- tls, not ("guid:" `B.isInfixOf` l), r <- localRefs l, missing r ]
    seeds _ = []
    claim taken (n, s) = (Set.unions [taken, g, ids extra], (n, inTheirs g, extra))
        where
            g = closure s (Set.fromList s) `Set.difference` taken
            extra = [ o | o <- addedByThem, Set.notMember (objId o) taken, any (`Set.member` g) (refs o) ]
    -- The objects of a set, in their order in theirs.
    inTheirs g = Map.elems (Map.fromList
        [ (i, o) | fid <- Set.toList g, Just (i, o) <- [Map.lookup fid theirPlace] ])
    theirPlace = Map.fromList [ (objId o, (i, o)) | (i, o) <- zip [0 :: Int ..] (fileObjects theirs) ]
    addedByThem = [ o | o <- fileObjects merged, Set.notMember (objId o) inOurs
                      , Map.member (objId o) theirObjects ]
    inOurs = ids (fileObjects ours)
    ids = Set.fromList . map objId
    refs o = [ r | l <- objBody o, not ("guid:" `B.isInfixOf` l), r <- localRefs l ]
    moved = Set.fromList [ objId o | (_, _, extra) <- groups, o <- extra ]
    inGroups = Set.fromList [ objId o | (_, objs, _) <- groups, o <- objs ]
    settled = Set.fromList [ n | (n, DanglingRef fid _ ref) <- numbered
                               , Set.member fid moved, Set.member ref inGroups ]
    closure [] seen = seen
    closure (x : xs) seen = closure (new ++ xs) (foldr Set.insert seen new) where
        new = [ y | y <- linked x, Set.notMember y seen, missing y ]
    linked x = [ r | Just o <- [Map.lookup x theirObjects], l <- objBody o
               , not ("guid:" `B.isInfixOf` l), r <- localRefs l ]
        ++ Map.findWithDefault [] x parts
    parts = Map.fromListWith (++) [ (p, [objId o]) | o <- fileObjects theirs, missing (objId o)
                                  , p <- fieldRefs "m_PrefabInstance" o ]
    missing y = Map.member y theirObjects && Set.notMember y inMerged
    -- The nearest object before it in theirs that is in the result.
    anchor first = Map.findWithDefault Nothing (objId first) keptBefore
    keptBefore = Map.fromList (zip (map objId (fileObjects theirs)) (scanl kept Nothing (fileObjects theirs)))
    kept prev o
        | objId o `Set.member` inMerged = Just (objId o)
        | otherwise = prev
    back at = [ asLines (block n [] (concatMap allLines objs)) | (n, objs) <- fromMaybe [] (Map.lookup at restored) ]

    pieces = asLines (fileHeader merged)
        : concat [ [ objectPiece o | Set.notMember (objId o) moved ] ++ back (Just (objId o))
                 | o <- fileObjects merged ]
        ++ back Nothing

    -- An object as it is, or cut into lines when it has a conflict.
    objectPiece o = maybe raw (asLines . edit (allLines o)) (Map.lookup (objId o) about) where
        raw = (B.snoc (objHeader o) '\n' <> objText o, Left (1 + B.count '\n' (objText o)))
        edit ls cs = foldl (apply o) ls cs

    -- One conflict inside an object's lines.
    apply _ ls (n, DeletedByThem _) = block n ls []
    apply o ls (n, FieldConflict _ _ _ ours' theirs') = case ours' of
        Just ols | Just i <- findSub ols ls -> take i ls ++ block n ols tls ++ drop (i + length ols) ls
        _ -> let p = insertAt o tls ls in take p ls ++ block n [] tls ++ drop p ls
        where tls = fromMaybe [] theirs'
    apply _ ls _ = ls

    -- Where a field our branch removed goes: after the line that comes
    -- before it in their version of the object, or at the end.
    insertAt o tls ls = fromMaybe (length ls) $ do
        their <- allLines <$> Map.lookup (objId o) theirObjects
        i <- findSub tls their
        prev <- if i > 0 then Just (their !! (i - 1)) else Nothing
        (+ 1) <$> lookup prev (zip ls [0 ..])

    block n ours' theirs' = ("<<<<<<< " <> us <> " (conflict " <> num n <> ")") : ours'
        ++ ["======="] ++ theirs' ++ [">>>>>>> " <> them]

    -- Lines of each conflict: markers where they are, else the field or object.
    lineMap = Map.fromListWith (\_ first -> first) (concat (zipWith located (scanl (+) 1 (map size pieces)) pieces))
    located _ (_, Left _) = []
    located start (_, Right ls) = [ (n, start + i) | (i, l) <- zip [0 ..] ls, Just n <- [marker l] ]
        ++ [ (n, start + i) | (i, n) <- others ls ]
    others ls@(h : _) = [ (fromMaybe 0 (findField key ls), n)
                        | Just cs <- [Map.lookup (headerId h) about], (n, DanglingRef _ key _) <- cs ]
        ++ [ (0, n) | Just cs <- [Map.lookup (headerId h) about], (n, StrayChild _ _) <- cs ]
    others [] = []
    findField key = lookup True . flip zip [0 ..] . map (B.isPrefixOf (key <> ":") . B.dropWhile (== ' '))
    marker l = B.stripPrefix "<<<<<<< " l >>= B.stripSuffix ")" . snd . B.breakSubstring "(conflict " >>=
        B.stripPrefix "(conflict " >>= fmap fst . B.readInt
    headerId h = maybe 0 fst (B.readInteger (B.drop 1 (B.dropWhile (/= '&') h)))

    size (_, Left n) = n
    size (_, Right ls) = length ls
    asLines ls = (B.unlines ls, Right ls)
    allLines o = objHeader o : objBody o
    num = B.pack . show

-- | Where a list of lines appears inside another.
findSub :: [Line] -> [Line] -> Maybe Int
findSub [] _ = Nothing
findSub xs ys = lookup True (zip (map (xs `isPrefixOf`) (tails ys)) [0 ..])
