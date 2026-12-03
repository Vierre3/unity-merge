{-# LANGUAGE OverloadedStrings #-}
-- | Three-way merge of Unity files, object by object, then field by field.
--
-- For every fileId we look at its base / ours / theirs versions and apply
-- the classic 3-way rule: if only one side changed it, take that side; if
-- both made the same change, take it. If both changed the same object
-- differently, the same rule is applied again to each of its fields, and
-- once more inside a field when its items or sub-fields have an identity.
-- Adding and deleting are just changes from/to "Nothing".
module Unity.Merge
    ( Conflict (..)
    , threeWay
    , mergeUnity
    , mergeSet
    , refsIn
    , fieldRefs
    ) where

import Data.Bifunctor (first)
import qualified Data.ByteString.Char8 as B
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (mapAccumL)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Unity.Yaml

data Conflict
    = DeletedByUs FileId     -- ^ we deleted the object, they changed it (stays deleted)
    | DeletedByThem FileId   -- ^ we changed the object, they deleted it (ours is kept)
    -- | Both sides changed this field of the object differently (ours is
    -- kept). Carries ours' and theirs' lines; Nothing = field removed.
    | FieldConflict FileId B.ByteString (Maybe [Line]) (Maybe [Line])
    -- | A field of object X references fileId Y, which no longer exists.
    | DanglingRef FileId B.ByteString FileId
    -- | Transform X lists Y as a child, but Y's m_Father is another object.
    | StrayChild FileId FileId
    deriving (Eq, Ord, Show)

-- | The core rule, for any comparable value. Nothing = absent.
threeWay :: Eq a => Maybe a -> Maybe a -> Maybe a -> Either () (Maybe a)
threeWay base ours theirs
    | ours == theirs = Right ours
    | ours == base   = Right theirs
    | theirs == base = Right ours
    | otherwise      = Left ()

-- | A merged value (Nothing = absent) and the conflicts found on the way.
type Merged a = (Maybe a, [Conflict])

-- | The core rule again, with a fallback for when both sides changed.
settle :: Eq a => Merged a -> Maybe a -> Maybe a -> Maybe a -> Merged a
settle fallback b o t = either (const fallback) (\r -> (r, [])) (threeWay b o t)

-- | Merge three lists of items identified by a key. Keeps ours' order,
-- then the items only theirs has, in their order. A key used twice in a
-- list is told apart by its rank, so no item is ever dropped.
mergeKeyed :: Ord k => (a -> k) -> (k -> Maybe a -> Maybe a -> Maybe a -> Merged a)
    -> [a] -> [a] -> [a] -> ([a], [Conflict])
mergeKeyed key merge base ours theirs =
    (mapMaybe fst results, concatMap snd results) where
        ranked xs = zip (ranks (map key xs)) xs
        index = Map.fromList . ranked
        (b, o, t) = (index base, index ours, index theirs)
        order = nubOrd (map fst (ranked ours ++ ranked theirs))
        results = [ merge k (Map.lookup i b) (Map.lookup i o) (Map.lookup i t) | i@(k, _) <- order ]

-- | Each key with the number of times it was already seen.
ranks :: Ord k => [k] -> [(k, Int)]
ranks = snd . mapAccumL rank Map.empty where
    rank seen k = (Map.insertWith (+) k 1 seen, (k, Map.findWithDefault 0 k seen))

-- | Merge three parsed files. Always returns a file (keeping "ours" where
-- there is a conflict) plus the list of conflicts; an empty list means a
-- clean merge.
mergeUnity :: UnityFile -> UnityFile -> UnityFile -> (UnityFile, [Conflict])
mergeUnity base ours theirs' = (merged, conflicts ++ broken) where
    theirs = renumber base ours theirs'
    (objs, conflicts) = mergeKeyed objId mergeObject
        (fileObjects base) (fileObjects ours) (fileObjects theirs)
    header = either (const (fileHeader ours)) (fromMaybe [])
        $ threeWay (Just (fileHeader base)) (Just (fileHeader ours)) (Just (fileHeader theirs))
    merged = UnityFile header objs
    -- Only what this merge broke, not what a side already had: the objects
    -- with a finding are checked again in ours and theirs, and only them.
    checks f only = danglingRefs f only ++ strayChildren f only
    found = checks merged (const True)
    concerned = Set.fromList (map subject found)
    known = Set.fromList (concatMap (\f -> checks f (`Set.member` concerned)) [ours, theirs])
    broken = filter (`Set.notMember` known) found

-- | The object a conflict is about.
subject :: Conflict -> FileId
subject (DeletedByUs fid) = fid
subject (DeletedByThem fid) = fid
subject (FieldConflict fid _ _ _) = fid
subject (DanglingRef fid _ _) = fid
subject (StrayChild fid _) = fid

-- | Unity numbers some new objects in sequence (a component added to an
-- object that came from a prefab, for instance), so both sides can give the
-- same fileId to two objects of different classes. Move theirs' to the next
-- free fileId, along with every reference theirs makes to it. Done in one
-- pass, and lines that reference none of them are left as they are.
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
        rename x = case Map.lookup (objId x) moves of
            Just new -> object new (swap ("&" <> num (objId x)) ("&" <> num new) (objHeader x)) body
            Nothing -> object (objId x) (objHeader x) body
            where body = map line (objBody x)
        line l
            | "guid:" `B.isInfixOf` l = l
            | otherwise = foldr relink l [ (old, new) | old <- localRefs l, Just new <- [Map.lookup old moves] ]
        relink (old, new) = swap ("fileID: " <> num old) ("fileID: " <> num new)
        num = B.pack . show

-- | Replace a number written after some prefix, wherever it is not just
-- the beginning of a longer number.
swap :: Line -> Line -> Line -> Line
swap from to = go where
    go s = edit (B.breakSubstring from s)
    edit (before, found)
        | B.null found = before
        | digitFirst rest = before <> from <> go rest
        | otherwise = before <> to <> go rest
        where rest = B.drop (B.length from) found
    digitFirst = maybe False (isDigit . fst) . B.uncons

-- | One object. When both sides changed it, merge its fields instead; a
-- missing base (both sides added it) counts as an object with no fields.
mergeObject :: FileId -> Maybe UnityObject -> Maybe UnityObject -> Maybe UnityObject
    -> Merged UnityObject
mergeObject fid b o t = settle (both o t) b o t where
    both (Just o') (Just t') = first (Just . fromFields fid)
        $ mergeKeyed fst (mergeField fid 2 "") (maybe [] fields b) (fields o') (fields t')
    both Nothing _ = (o, [DeletedByUs fid])
    both _ _ = (o, [DeletedByThem fid])

-- | One field, indented by n spaces, of the object fid; parent is the
-- path of the block it sits in ("" at the top). When both sides changed
-- it, look inside: a list whose items have an identity is merged item by
-- item, a block of fields (a "key:" line, then fields indented deeper)
-- field by field, at any depth. Anything else is a conflict.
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
    inside _ _ = (o, [FieldConflict fid path (snd <$> o) (snd <$> t)])

    pad = B.replicate n ' '
    -- A block's "key:" line; a value on that line, or a deeper line that is
    -- not a field (a wrapped string, say), is not a block.
    block (_, header : next : _)
        | header == pad <> key <> ":" && isFieldAt (n + 2) next = Just header
    block _ = Nothing
    sub = maybe [] (fieldsAt (n + 2) . drop 1 . snd)
    -- The items of a list: groups of lines, each starting with "- ".
    items (_, ls) = case drop 1 ls of
        is | all dash (take 1 is) -> Just (cut dash is)
        _ -> Nothing
    dash = ((pad <> "- ") `B.isPrefixOf`)
    item k b' o' t' = settle (o', [FieldConflict fid (entry k) o' t']) b' o' t'
    entry k = maybe path ("override of " <>) (B.stripPrefix (pad <> "  propertyPath: ") (last k))
    list [] = [pad <> key <> ": []"]
    list is = (pad <> key <> ":") : is

-- | Lists whose items have an identity, so they merge item by item: the
-- number of lines that identify an item. m_Children and the like are sets
-- of references; a prefab instance's m_Modifications has one item per
-- overridden property, identified by its target and propertyPath. Other
-- lists are positional (m_Materials: one slot per line) and are not here.
keyedLists :: [(B.ByteString, Int)]
keyedLists = [("m_Children", 1), ("m_Component", 1), ("m_Roots", 1), ("m_Modifications", 2)]

-- | What keyed lists do with one-line items: a three-way merge of sets kept
-- as lists. Ours without what theirs removed, then what theirs added.
mergeSet :: Ord a => [a] -> [a] -> [a] -> [a]
mergeSet b o t = fst (mergeKeyed id (\_ -> settle (Nothing, [])) b o t)

-- | References to local objects ("fileID: N" without a guid) that point to
-- an object missing from the file. 0 means "null reference" and is fine.
-- The bytes of each object are scanned first; only an object with a
-- suspect reference is cut into fields and lines, to check it and name the
-- field. Only the objects whose fileId passes the test are looked at.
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
        -- Lost and not written "fileID: N, guid: ...". The exact test below
        -- skips every line with a guid, so it never finds more than this.
        suspect (r, rest) = lost r && not (", guid:" `B.isPrefixOf` rest)
        missing line
            | "guid:" `B.isInfixOf` line = []   -- refs with a guid point to other assets
            | otherwise = filter lost (localRefs line)

-- | Children listed by a Transform while their own m_Father names another
-- parent: what is left when both sides moved the same object.
-- Only the parents whose fileId passes the test are looked at.
strayChildren :: UnityFile -> (FileId -> Bool) -> [Conflict]
strayChildren f only =
    [ StrayChild (objId o) child
    | o <- fileObjects f
    , only (objId o)
    , child <- fieldRefs "m_Children" o
    , Just father <- [Map.lookup child objects >>= listToMaybe . reverse . fieldRefs "m_Father"]
    , father /= objId o ] where
        objects = Map.fromList [ (objId o, o) | o <- fileObjects f ]

-- | The local references written in one of the fields.
refsIn :: B.ByteString -> [Field] -> [FileId]
refsIn key = concatMap localRefs . fromMaybe [] . lookup key

-- | The same, read straight from the object's bytes: from its "  key:" line
-- to the next top-level field, without cutting the object into lines.
fieldRefs :: B.ByteString -> UnityObject -> [FileId]
fieldRefs key o = localRefs (B.take (end 0) start) where
    start = B.drop 1 (snd (B.breakSubstring ("\n  " <> key <> ":") (objText o)))
    end from = stop (B.breakSubstring "\n  " (B.drop from start)) where
        stop (before, rest)
            | B.null rest = B.length start
            | topLevel (B.drop 3 rest) = from + B.length before + 1
            | otherwise = end (from + B.length before + 3)
    -- Two spaces then a key: not a deeper line, a list item or a blank one.
    topLevel s = maybe False (\(c, _) -> c `notElem` (" -\n" :: String)) (B.uncons s)

-- | All N in "fileID: N" occurrences on a line.
localRefs :: Line -> [FileId]
localRefs = map fst . refsAfter

-- | Each "fileID: N" of some text, as N and what follows it.
refsAfter :: B.ByteString -> [(FileId, B.ByteString)]
refsAfter = go . next where
    go s
        | B.null s = []
        | otherwise = maybe id (:) (B.readInteger s) (go (next s))
    -- What follows the next "fileID: ", or nothing.
    next = B.drop (B.length tag) . snd . B.breakSubstring tag
    tag = "fileID: "
