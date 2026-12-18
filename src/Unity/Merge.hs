{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- | Three-way merge of Unity files: object by object, then field by field
-- inside the objects both sides changed. Adding or deleting is a change
-- from or to Nothing.
module Unity.Merge
    ( Conflict (..)
    , threeWay
    , mergeUnity
    , subject
    , mergeSet
    , refsIn
    , fieldRefs
    , localRefs
    ) where

import Data.Bifunctor (first)
import qualified Data.ByteString.Char8 as B
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (isSubsequenceOf, mapAccumL)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Unity.Yaml

data Conflict
    = DeletedByUs FileId     -- ^ we deleted it, they changed it (stays deleted)
    | DeletedByThem FileId   -- ^ we changed it, they deleted it (ours kept)
    | FieldConflict FileId B.ByteString (Maybe [Line]) (Maybe [Line]) (Maybe [Line])
                             -- ^ field changed on both sides: base, ours, theirs (ours kept)
    | DanglingRef FileId B.ByteString FileId
                             -- ^ a field references a missing object
    | StrayChild FileId FileId
                             -- ^ lists a child whose m_Father is another object
    deriving (Eq, Ord, Show)

-- | The 3-way rule. Nothing = absent, Left = both changed differently.
threeWay :: Eq a => Maybe a -> Maybe a -> Maybe a -> Either () (Maybe a)
threeWay base ours theirs
    | ours == theirs = Right ours
    | ours == base   = Right theirs
    | theirs == base = Right ours
    | otherwise      = Left ()

-- | A merged value (Nothing = absent) and its conflicts.
type Merged a = (Maybe a, [Conflict])

-- | The 3-way rule, with a fallback when both sides changed.
settle :: Eq a => Merged a -> Maybe a -> Maybe a -> Maybe a -> Merged a
settle fallback b o t = either (const fallback) (, []) (threeWay b o t)

-- | Merge three keyed lists: ours' order, then what only theirs has.
-- Repeated keys are told apart by rank, so nothing is dropped.
mergeKeyed :: Ord k => (a -> k) -> (k -> Maybe a -> Maybe a -> Maybe a -> Merged a)
    -> [a] -> [a] -> [a] -> ([a], [Conflict])
mergeKeyed key merge base ours theirs =
    (mapMaybe fst results, concatMap snd results) where
        ranked xs = zip (ranks (map key xs)) xs
        index = Map.fromList . ranked
        (b, o, t) = (index base, index ours, index theirs)
        order = nubOrd (map fst (ranked ours ++ ranked theirs))
        results = [ merge k (Map.lookup i b) (Map.lookup i o) (Map.lookup i t) | i@(k, _) <- order ]

-- | Each key with how many times it was seen before.
ranks :: Ord k => [k] -> [(k, Int)]
ranks = snd . mapAccumL rank Map.empty where
    rank seen k = (Map.insertWith (+) k 1 seen, (k, Map.findWithDefault 0 k seen))

-- | Merge three files: the result (ours where in conflict) and the conflicts.
mergeUnity :: UnityFile -> UnityFile -> UnityFile -> (UnityFile, [Conflict])
mergeUnity base ours theirs
    | null back = (merged, found)
    | otherwise = (merged { fileObjects = concatMap withBack (fileObjects merged) ++ unplaced }, remaining)
    where
        (merged, found) = mergeOnce base ours theirs
        -- Unity removes a stripped object (the stand-in for a part of a prefab
        -- instance) once nothing uses it. One that a side dropped, that the
        -- result still uses, and whose prefab instance is in the result comes
        -- back, in its base version, with the broken references it fixes gone.
        back = [ o | o <- fileObjects base, Set.member (objId o) missingRefs
                   , "stripped" `B.isSuffixOf` objHeader o
                   , all (`Set.member` inResult) (fieldRefs "m_PrefabInstance" o) ]
        missingRefs = Set.fromList [ ref | DanglingRef _ _ ref <- found ]
        inResult = Set.fromList (map objId (fileObjects merged))
        remaining = filter (not . fixed) found
        fixed (DanglingRef _ _ ref) = ref `elem` map objId back
        fixed _ = False
        -- Each goes after the object before it in ours (or base) that is in
        -- the result, or at the end.
        withBack o = o : Map.findWithDefault [] (objId o) placed
        placed = Map.fromListWith (flip (++)) [ (p, [o]) | o <- back, Just p <- [spot o] ]
        unplaced = [ o | o <- back, Nothing <- [spot o] ]
        spot o = Map.findWithDefault Nothing (objId o) (Map.union (keptBefore ours) (keptBefore base))
        keptBefore f = Map.fromList (zip (map objId (fileObjects f)) (scanl kept Nothing (fileObjects f)))
        kept prev o
            | Set.member (objId o) inResult = Just (objId o)
            | otherwise = prev

-- | One merge pass.
mergeOnce :: UnityFile -> UnityFile -> UnityFile -> (UnityFile, [Conflict])
mergeOnce base ours theirs' = (merged, conflicts ++ broken) where
    theirs = renumber base ours theirs'
    (objs, conflicts) = mergeKeyed objId mergeObject
        (fileObjects base) (fileObjects ours) (fileObjects theirs)
    header = either (const (fileHeader ours)) (fromMaybe [])
        $ threeWay (Just (fileHeader base)) (Just (fileHeader ours)) (Just (fileHeader theirs))
    merged = UnityFile header objs
    -- Only report what the merge broke: findings already in ours or theirs
    -- (checked for the concerned objects only) are left out.
    checks f only = danglingRefs f only ++ strayChildren f only
    found = checks merged (const True)
    concerned = Set.fromList (map subject found)
    known = Set.fromList (concatMap (\f -> checks f (`Set.member` concerned)) [ours, theirs])
    broken = filter (`Set.notMember` known) found

-- | The object a conflict is about.
subject :: Conflict -> FileId
subject (DeletedByUs fid) = fid
subject (DeletedByThem fid) = fid
subject (FieldConflict fid _ _ _ _) = fid
subject (DanglingRef fid _ _) = fid
subject (StrayChild fid _) = fid

-- | When both sides added different objects under the same fileId (Unity
-- numbers some new components in sequence), give theirs a free fileId and
-- update theirs' references to it.
renumber :: UnityFile -> UnityFile -> UnityFile -> UnityFile
renumber base ours theirs
    | Map.null moves = theirs
    | otherwise = theirs { fileObjects = map rename (fileObjects theirs) } where
        kind = take 2 . B.words . objHeader   -- "---" and the class, "!u!65"
        index f = Map.fromList [ (objId x, kind x) | x <- fileObjects f ]
        (b, o) = (index base, index ours)
        clashes = [ objId x | x <- fileObjects theirs, Map.notMember (objId x) b
                  , Just k <- [Map.lookup (objId x) o], k /= kind x ]
        used = Set.fromList (concatMap (map objId . fileObjects) [base, ours, theirs])
        moves = Map.fromList (snd (mapAccumL pick used clashes))
        pick taken old = (Set.insert new taken, (old, new)) where
            new = until (`Set.notMember` taken) (+ 1) (old + 1)
        rename x = checkId (Map.lookup (objId x) moves) where
            checkId (Just new) = object new (swap ("&" <> num (objId x)) ("&" <> num new) (objHeader x)) body
            checkId Nothing = object (objId x) (objHeader x) body
            body = map line (objBody x)
        line l
            | "guid:" `B.isInfixOf` l = l
            | otherwise = foldr relink l [ (old, new) | old <- localRefs l, Just new <- [Map.lookup old moves] ]
        relink (old, new) = swap ("fileID: " <> num old) ("fileID: " <> num new)
        num = B.pack . show

-- | Replace "from" with "to" where it is not followed by a digit.
swap :: Line -> Line -> Line -> Line
swap from to = go where
    go s = edit (B.breakSubstring from s)
    edit (before, found)
        | B.null found = before
        | digitFirst rest = before <> from <> go rest
        | otherwise = before <> to <> go rest
        where rest = B.drop (B.length from) found
    digitFirst = maybe False (isDigit . fst) . B.uncons

-- | One object; when both sides changed it, its fields are merged. When
-- one side deleted it and the other only removed lines from it (Unity does
-- that to a component whose script is gone), it is deleted.
mergeObject :: FileId -> Maybe UnityObject -> Maybe UnityObject -> Maybe UnityObject
    -> Merged UnityObject
mergeObject fid b o t = settle (both o t) b o t where
    both (Just o') (Just t') = first (Just . fromFields fid)
        $ mergeKeyed fst (mergeField fid 2 "") (maybe [] fields b) (fields o') (fields t')
    both Nothing (Just t') | onlyRemoved t' = (Nothing, [])
    both Nothing _ = (o, [DeletedByUs fid])
    both (Just o') Nothing | onlyRemoved o' = (Nothing, [])
    both _ _ = (o, [DeletedByThem fid])
    onlyRemoved x = maybe False (\b' -> objBody x `isSubsequenceOf` objBody b') b

-- | One field, indented by n spaces; parent is its path ("" at the top).
-- When both sides changed it, a keyed list merges item by item and a block
-- of fields field by field; anything else is a conflict.
mergeField :: FileId -> Int -> B.ByteString -> B.ByteString -> Maybe Field -> Maybe Field -> Maybe Field
    -> Merged Field
mergeField fid n parent key b o t = settle (inside o t) b o t where
    path = parent <> key
    inside (Just o') (Just t')
        | Just size <- lookup key keyedLists, Just os <- items o', Just ts <- items t' =
            first (\is -> Just (key, list (concat is)))
                $ mergeKeyed (take size) item (fromMaybe [] (b >>= items)) os ts
        | Just header <- block o', Just _ <- block t' =
            first (\fs -> Just (key, header : concatMap snd fs))
                $ mergeKeyed fst (mergeField fid (n + 2) (path <> ".")) (sub b) (sub o) (sub t)
    inside _ _ = (o, [FieldConflict fid path (snd <$> b) (snd <$> o) (snd <$> t)])

    pad = B.replicate n ' '
    -- A bare "key:" line followed by deeper fields (not a wrapped string).
    block (_, header : next : _)
        | header == pad <> key <> ":" && isFieldAt (n + 2) next = Just header
    block _ = Nothing
    sub = maybe [] (fieldsAt (n + 2) . drop 1 . snd)
    -- A list's items: groups of lines starting with "- ".
    items (_, _ : ls)
        | all dash (take 1 ls) = Just (cut dash ls)
    items _ = Nothing
    dash = ((pad <> "- ") `B.isPrefixOf`)
    item k b' o' t' = settle (o', [FieldConflict fid (entry k) b' o' t']) b' o' t'
    entry k = maybe path ("override of " <>) (B.stripPrefix (pad <> "  propertyPath: ") (last k))
    list [] = [pad <> key <> ": []"]
    list is = (pad <> key <> ":") : is

-- | Lists merged item by item, with how many lines identify an item: sets
-- of references, a prefab instance's overrides (by target and property)
-- and its added or removed objects. Other lists are positional
-- (m_Materials) and stay field conflicts.
keyedLists :: [(B.ByteString, Int)]
keyedLists =
    [ ("m_Children", 1), ("m_Component", 1), ("m_Roots", 1), ("m_Modifications", 2)
    , ("m_AddedGameObjects", 3), ("m_AddedComponents", 3)
    , ("m_RemovedComponents", 1), ("m_RemovedGameObjects", 1) ]

-- | A keyed list of one-line items: a 3-way merge of sets.
mergeSet :: Ord a => [a] -> [a] -> [a] -> [a]
mergeSet b o t = fst (mergeKeyed id (\_ -> settle (Nothing, [])) b o t)

-- | Local references (no guid, not 0) to objects missing from the file, in
-- the objects that pass the test. Objects are scanned as bytes first and
-- only cut into fields when a reference looks suspect.
danglingRefs :: UnityFile -> (FileId -> Bool) -> [Conflict]
danglingRefs f only =
    [ DanglingRef (objId o) key ref
    | o <- fileObjects f
    , only (objId o)
    , any suspect (refsAfter (objText o))
    , (key, ls) <- fields o
    , ref <- concatMap missing ls ] where
        ids = Set.fromList (map objId (fileObjects f))
        lost r = r /= 0 && Set.notMember r ids
        -- Never misses one: the exact test below skips more (whole guid lines).
        suspect (r, rest) = lost r && not (", guid:" `B.isPrefixOf` rest)
        missing line
            | "guid:" `B.isInfixOf` line = []   -- refs with a guid point to other assets
            | otherwise = filter lost (localRefs line)

-- | Children whose m_Father is not the parent listing them (both sides moved
-- the same object), for the parents that pass the test.
strayChildren :: UnityFile -> (FileId -> Bool) -> [Conflict]
strayChildren f only =
    [ StrayChild (objId o) child
    | o <- fileObjects f
    , only (objId o)
    , child <- fieldRefs "m_Children" o
    , Just father <- [Map.lookup child objects >>= listToMaybe . reverse . fieldRefs "m_Father"]
    , father /= objId o ] where
        objects = Map.fromList [ (objId o, o) | o <- fileObjects f ]

-- | The references in a field.
refsIn :: B.ByteString -> [Field] -> [FileId]
refsIn key = maybe [] (concatMap localRefs) . lookup key

-- | The same, read from the object's bytes without cutting it into lines.
fieldRefs :: B.ByteString -> UnityObject -> [FileId]
fieldRefs key o = localRefs (B.take (end 0) start) where
    start = B.drop 1 (snd (B.breakSubstring ("\n  " <> key <> ":") (objText o)))
    end from = stop (B.breakSubstring "\n  " (B.drop from start)) where
        stop (before, rest)
            | B.null rest = B.length start
            | topLevel (B.drop 3 rest) = from + B.length before + 1
            | otherwise = end (from + B.length before + 3)
    -- A top-level field line, not a deeper, list or blank one.
    topLevel s = maybe False (\(c, _) -> c `notElem` (" -\n" :: String)) (B.uncons s)

-- | Every N in "fileID: N".
localRefs :: Line -> [FileId]
localRefs = map fst . refsAfter

-- | Every N in "fileID: N", with the text after it.
refsAfter :: B.ByteString -> [(FileId, B.ByteString)]
refsAfter = go . next where
    go s
        | B.null s = []
        | otherwise = maybe id (:) (B.readInteger s) (go (next s))
    -- What follows the next "fileID: ", or nothing.
    next = B.drop (B.length tag) . snd . B.breakSubstring tag
    tag = "fileID: "
