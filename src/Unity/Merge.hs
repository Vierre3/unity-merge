-- | Three-way merge of Unity files, object by object.
--
-- For every fileId we look at its base / ours / theirs versions and apply
-- the classic 3-way rule: if only one side changed it, take that side; if
-- both made the same change, take it; otherwise it's a conflict.
-- Adding and deleting objects are just changes from/to "Nothing".
module Unity.Merge
    ( Conflict (..)
    , threeWay
    , mergeUnity
    , danglingRefs
    ) where

import Data.Char (isDigit)
import Data.Either(fromRight)
import Data.List (isInfixOf, isPrefixOf, nub, tails)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Unity.Yaml

data Conflict
    = BothChanged FileId          -- ^ both sides edited (or one edited, one deleted) the same object
    | DanglingRef FileId FileId   -- ^ object X references fileId Y, which no longer exists
    deriving (Eq, Show)

-- | The core rule, for any comparable value. Nothing = absent.
threeWay :: Eq a => Maybe a -> Maybe a -> Maybe a -> Either () (Maybe a)
threeWay base ours theirs
    | ours == theirs = Right ours
    | ours == base   = Right theirs
    | theirs == base = Right ours
    | otherwise      = Left ()

-- | Merge three parsed files. Always returns a file (keeping "ours" for
-- conflicting objects) plus the list of conflicts; an empty list means a
-- clean merge.
mergeUnity :: UnityFile -> UnityFile -> UnityFile -> (UnityFile, [Conflict])
mergeUnity base ours theirs = (merged, conflicts ++ danglingRefs merged) where
    index f = Map.fromList [(objId o', o') | o' <- fileObjects f]
    (b, o, t) = (index base, index ours, index theirs)

    -- Keep "ours" order, then objects that only "theirs" has, in their order.
    order = nub (map objId (fileObjects ours) ++ map objId (fileObjects theirs))

    results = [ (fid, threeWay (Map.lookup fid b) (Map.lookup fid o) (Map.lookup fid t)) | fid <- order ]

    conflicts = [BothChanged fid | (fid, Left ()) <- results]
    kept = [ obj | (fid, r) <- results, Just obj <- [fromRight (Map.lookup fid o) r] ]

    merged = UnityFile (fileHeader ours) kept

-- | References to local objects ("fileID: N" without a guid) that point to
-- an object missing from the file. 0 means "null reference" and is fine.
danglingRefs :: UnityFile -> [Conflict]
danglingRefs f =
    [ DanglingRef (objId o) ref
    | o <- fileObjects f
    , line <- objBody o
    , not ("guid:" `isInfixOf` line)   -- refs with a guid point to other assets
    , ref <- localRefs line
    , ref /= 0
    , not (ref `Set.member` ids) ] where
        ids = Set.fromList (map objId (fileObjects f))

-- | All N in "fileID: N" occurrences on a line.
localRefs :: String -> [FileId]
localRefs line =
    [ read num
    | rest <- tails line
    , "fileID: " `isPrefixOf` rest
    , num <- [number (drop (length "fileID: ") rest)]
    , any isDigit num ] where
        number ('-' : ds) = '-' : takeWhile isDigit ds
        number ds = takeWhile isDigit ds
