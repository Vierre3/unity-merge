{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import qualified Data.ByteString.Char8 as B
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Hspec
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck
import Unity.Markers
import Unity.Merge
import Unity.Report
import Unity.Yaml

load :: B.ByteString -> IO UnityFile
load = either fail pure . parseUnity

num :: Show a => a -> B.ByteString
num = B.pack . show

-- | The fields the conflicts are about (other conflicts are left out).
fieldKeys :: [Conflict] -> [B.ByteString]
fieldKeys cs = [ key | FieldConflict _ key _ _ _ <- cs ]

-- | A line has no "\n" in it.
noNL :: String -> String
noNL = filter (/= '\n')

main :: IO ()
main = hspec $ do
  describe "parse/render" $ do
    it "gives back the exact original text" $ do
      let src = baseText
      fmap renderUnity (parseUnity src) `shouldBe` Right src

    it "reads fileIds from document headers" $ do
      f <- load baseText
      map objId (fileObjects f) `shouldBe` [100, 200]

    it "accepts 'stripped' headers" $
      fmap (map objId . fileObjects) (parseUnity "%YAML 1.1\n--- !u!1 &7 stripped\nX:\n")
        `shouldBe` Right [7]

    it "cuts an object into fields without losing a character" $ property $ \h body ->
      let o = object 1 (B.pack (noNL h)) (map (B.pack . noNL) body)
      in concatMap snd (fields o) == objHeader o : objBody o && fromFields 1 (fields o) == o

    it "keeps list items and nested lines with their field" $
      map fst (fields (object 1 "--- !u!1 &1"
        ["GameObject:", "  m_Component:", "  - component: {fileID: 2}", "  m_Pos:", "    x: 1"]))
        `shouldBe` ["", "m_Component", "m_Pos"]

  describe "threeWay" $ do
    let tw = threeWay :: Maybe Int -> Maybe Int -> Maybe Int -> Either () (Maybe Int)
    it "no change keeps the value"      $ property $ \x -> tw x x x == Right x
    it "only theirs changed takes theirs" $ property $ \b t -> tw b b t == Right t
    it "only ours changed takes ours"   $ property $ \b o -> tw b o b == Right o
    it "same change on both sides"      $ property $ \b x -> tw b x x == Right x
    it "different changes conflict"     $ property $ \b o t ->
      o /= b && t /= b && o /= t ==> tw b o t == Left ()

  describe "mergeSet" $ do
    let ms = mergeSet :: [Int] -> [Int] -> [Int] -> [Int]
        set = Set.fromList
    it "keeps ours when theirs did not change" $ property $ \b o -> ms b o b == o
    it "takes theirs' set when ours did not change" $ property $ \b t ->
      set (ms b b t) == set t
    it "keeps what a side added and drops what a side removed" $ property $ \b' o' t' ->
      let (b, o, t) = (nub b', nub o', nub t')   -- sets: no repeated item
      in set (ms b o t) == Set.unions
          [ set o `Set.intersection` set t, set o Set.\\ set b, set t Set.\\ set b ]

  describe "mergeUnity on the sample scene" $ do
    it "merges both sides' edits and additions without conflict" $ do
      [b, o, t] <- mapM load [baseText, oursText, theirsText]
      let (merged, conflicts) = mergeUnity b o t
          out = renderUnity merged
      conflicts `shouldBe` []
      map objId (fileObjects merged) `shouldBe` [100, 200, 300, 301, 400, 401]
      out `shouldSatisfy` ("m_Name: Hero" `B.isInfixOf`)
      out `shouldSatisfy` ("{x: 3, y: 0, z: 0}" `B.isInfixOf`)

    it "merges different fields of the same object" $ do
      let (merged, conflicts) = mergeUnity (player "Player" "0") (player "Hero" "0") (player "Player" "3")
      conflicts `shouldBe` []
      merged `shouldBe` player "Hero" "3"

    it "reports the field when both sides change it, and keeps ours" $ do
      let (merged, conflicts) = mergeUnity (player "Player" "0") (player "A" "0") (player "B" "3")
      conflicts `shouldBe`
        [FieldConflict 100 "m_Name" (Just ["  m_Name: Player"]) (Just ["  m_Name: A"]) (Just ["  m_Name: B"])]
      merged `shouldBe` player "A" "3"

    it "keeps a field added by theirs and drops one they removed" $ do
      let with ls = UnityFile [] [object 1 "--- !u!1 &1" ("GameObject:" : ls)]
          (merged, conflicts) = mergeUnity (with ["  a: 1", "  b: 1"])
            (with ["  a: 2", "  b: 1"]) (with ["  a: 1", "  c: 1"])
      conflicts `shouldBe` []
      merged `shouldBe` with ["  a: 2", "  c: 1"]

    it "merges children added on both sides and drops the one theirs removed" $ do
      let (merged, conflicts) = mergeUnity (parent [1, 2]) (parent [1, 2, 3]) (parent [2, 4])
      [ c | c@FieldConflict {} <- conflicts ] `shouldBe` []
      merged `shouldBe` parent [2, 3, 4]

    it "writes an emptied list the way Unity does" $
      fst (mergeUnity (parent [1, 2]) (parent [1]) (parent [2])) `shouldBe`
        UnityFile [] [object 1 "--- !u!4 &1" ["Transform:", "  m_Children: []"]]

    it "still conflicts on lists where position matters" $ do
      let mats xs = UnityFile [] [object 1 "--- !u!23 &1"
            ("MeshRenderer:" : "  m_Materials:" : map ("  - {fileID: 2, guid: " <>) xs)]
      snd (mergeUnity (mats ["a}"]) (mats ["b}"]) (mats ["c}"])) `shouldBe`
        [FieldConflict 1 "m_Materials"
          (Just ["  m_Materials:", "  - {fileID: 2, guid: a}"])
          (Just ["  m_Materials:", "  - {fileID: 2, guid: b}"])
          (Just ["  m_Materials:", "  - {fileID: 2, guid: c}"])]

    it "merges prefab overrides of different properties" $ do
      let (merged, conflicts) = mergeUnity (prefab [("x", "0"), ("y", "0")])
            (prefab [("x", "1"), ("y", "0")]) (prefab [("x", "0"), ("y", "2"), ("z", "3")])
      conflicts `shouldBe` []
      merged `shouldBe` prefab [("x", "1"), ("y", "2"), ("z", "3")]

    it "merges the objects added to a prefab instance on both sides" $ do
      let added :: [FileId] -> UnityFile
          added ids = UnityFile [] [object 1 "--- !u!1001 &1" (
            [ "PrefabInstance:", "  m_Modification:", "    serializedVersion: 3" ]
            ++ (if null ids then ["    m_AddedGameObjects: []"] else "    m_AddedGameObjects:" : concat
                 [ [ "    - targetCorrespondingSourceObject: {fileID: 5, guid: abc, type: 3}"
                   , "      insertIndex: -1", "      addedObject: {fileID: " <> num i <> "}" ] | i <- ids ])
            ++ [ "  m_SourcePrefab: {fileID: 1, guid: abc, type: 3}" ])]
      mergeUnity (added [10, 11]) (added [10, 11, 12]) (added [11, 13]) `shouldBe` (added [11, 12, 13], [])

    it "reports the property when both sides override it differently" $ do
      let (merged, conflicts) = mergeUnity (prefab [("x", "0")]) (prefab [("x", "1")]) (prefab [("x", "2")])
      fieldKeys conflicts
        `shouldBe` ["override of x"]
      merged `shouldBe` prefab [("x", "1")]

    it "keeps both objects when the two sides reuse a fileId for different classes" $ do
      let scene extra = UnityFile []
            (object 1 "--- !u!1 &1" ("GameObject:" : "  m_Component:" : map fst extra) : map snd extra)
          added cls name fid = ("  - component: {fileID: " <> num fid <> "}"
            , object fid ("--- !u!" <> cls <> " &" <> num fid) [name <> ":", "  m_GameObject: {fileID: 1}"])
          box = added "65" "BoxCollider" :: Integer -> (B.ByteString, UnityObject)
          audio = added "82" "AudioSource"
      mergeUnity (scene [box 10]) (scene [box 10, box 11]) (scene [box 10, audio 11])
        `shouldBe` (scene [box 10, box 11, audio 12], [])

    it "deletes an object one side deleted and the other only removed lines from" $ do
      let comp ls = UnityFile [] [object 5 "--- !u!114 &5" ("MonoBehaviour:" : ls)]
          gone = UnityFile [] []
          full = comp ["  m_GameObject: {fileID: 4}", "  docking: {fileID: 7}", "  key: 101"]
          stripped = comp ["  m_GameObject: {fileID: 4}"]
      mergeUnity full stripped gone `shouldBe` (gone, [])
      mergeUnity full gone stripped `shouldBe` (gone, [])
      snd (mergeUnity full (comp ["  m_GameObject: {fileID: 4}", "  key: 102"]) gone) `shouldBe` [DeletedByThem 5]

    it "reports which side deleted an object the other changed" $ do
      let gone = UnityFile [] []
      snd (mergeUnity (player "Player" "0") gone (player "B" "0")) `shouldBe` [DeletedByUs 100]
      snd (mergeUnity (player "Player" "0") (player "A" "0") gone) `shouldBe` [DeletedByThem 100]

    it "reports a dangling reference when ours deletes what theirs starts using" $ do
      let obj fid ls = object fid ("--- !u!1 &" <> num fid) ("GameObject:" : ls)
          target = obj 200 []
          user = obj 300 ["  m_Target: {fileID: 200}"]
      snd (mergeUnity (UnityFile [] [target]) (UnityFile [] []) (UnityFile [] [target, user]))
        `shouldBe` [DanglingRef 300 "m_Target" 200]

  describe "mergeUnity on any scene, even a broken one" $ modifyMaxSuccess (const 2000) $ do
    let objects = sort . map (\o -> objHeader o : objBody o) . fileObjects
    it "changes nothing when nothing changed" $ property $ \(Scene x) ->
      mergeUnity x x x == (x, [])
    it "gives ours back when only ours changed" $ property $ \(Scene b) (Scene o) ->
      fst (mergeUnity b o b) == o
    it "gives theirs' objects when only theirs changed" $ property $ \(Scene b) (Scene t) ->
      objects (fst (mergeUnity b b t)) == objects t
    it "never loses an object both sides still have" $ property $ \(Scene b) (Scene o) (Scene t) ->
      let ids = Set.fromList . map objId . fileObjects
      in (ids o `Set.intersection` ids t) `Set.isSubsetOf` ids (fst (mergeUnity b o t))

  describe "what the merge refuses or flags" $ do
    it "refuses a file that is not Unity YAML" $
      parseUnity "version https://git-lfs.github.com/spec/v1\noid sha256:abc\n"
        `shouldBe` Left "not a Unity YAML file"

    it "does not blame the merge for a reference that was already broken" $ do
      let x = UnityFile [] [object 1 "--- !u!1 &1" ["GameObject:", "  m_Ref: {fileID: 9}"]]
      snd (mergeUnity x x x) `shouldBe` []

    it "finds a field's references from the bytes as from its lines" $ property $ \(Scene x) ->
      and [ fieldRefs key o == refsIn key (fields o)
          | o <- fileObjects x, key <- ["m_Children", "m_Father", "a", "b"] ]

    it "flags a child left under two parents when both sides moved it" $ do
      let tr :: FileId -> FileId -> [FileId] -> UnityObject
          tr fid father kids = object fid ("--- !u!4 &" <> num fid)
            ("Transform:" : ("  m_Father: {fileID: " <> num father <> "}")
              : if null kids then ["  m_Children: []"]
                else "  m_Children:" : [ "  - {fileID: " <> num k <> "}" | k <- kids ])
          scene a b c father = UnityFile [] [tr 10 0 a, tr 20 0 b, tr 21 0 c, tr 30 father []]
      snd (mergeUnity (scene [30] [] [] 10) (scene [] [30] [] 20) (scene [] [] [30] 21)) `shouldBe`
        [ FieldConflict 30 "m_Father" (Just ["  m_Father: {fileID: 10}"])
            (Just ["  m_Father: {fileID: 20}"]) (Just ["  m_Father: {fileID: 21}"])
        , StrayChild 21 30 ]

    it "merges a side saved with Windows line endings with one saved without" $ do
      b <- load baseText
      let (o, t) = (oursText, theirsText)
      let parsed = either error id . parseUnity . withoutCR
      snd (mergeUnity b (parsed (withCR o)) (parsed t)) `shouldBe` []

    it "gives Windows line endings back exactly" $ property $ \ls ->
      let text = withCR (B.unlines (map (B.filter (`notElem` ("\r\n" :: String)) . B.pack) ls))
      in windowsEndings text || null ls ==> withCR (withoutCR text) == text

    it "merges inside nested blocks, at any depth" $ do
      let nested x y = UnityFile [] [object 1 "--- !u!1 &1"
            [ "Thing:", "  m_Block:", "    m_Inner:", "      x: " <> x, "      y: " <> y, "    z: 1" ]]
      mergeUnity (nested "0" "0") (nested "1" "0") (nested "0" "2") `shouldBe` (nested "1" "2", [])
      snd (mergeUnity (nested "0" "0") (nested "1" "0") (nested "2" "0")) `shouldBe`
        [FieldConflict 1 "m_Block.m_Inner.x" (Just ["      x: 0"]) (Just ["      x: 1"]) (Just ["      x: 2"])]

    it "does not mix two edits of a wrapped string" $ do
      let text a = UnityFile [] [object 1 "--- !u!1 &1"
            [ "Thing:", "  m_Text: 'first line", "    " <> a <> ": second'" ]]
      fieldKeys
        (snd (mergeUnity (text "x") (text "y") (text "z"))) `shouldBe` ["m_Text"]

  describe "markers and report" $ do
    let marked names o t (merged, cs) = withMarkers names o t merged cs
        text (chunks, _, _) = B.concat chunks
        -- Keep one side of every marked block.
        keep :: String -> B.ByteString -> B.ByteString
        keep side = B.unlines . go Nothing . B.lines where
          go _ [] = []
          go _ (l : ls) | "<<<<<<< " `B.isPrefixOf` l = go (Just "ours") ls
          go _ ("=======" : ls) = go (Just "theirs") ls
          go _ (l : ls) | ">>>>>>> " `B.isPrefixOf` l = go Nothing ls
          go m (l : ls) = [ l | maybe True (== side) m ] ++ go m ls
        -- The scene: a prefab instance (1) and its GameObject (2). Ours deletes
        -- both; theirs changes the instance and adds a script (3) onto 2.
        obj fid cls ls = object fid ("--- !u!" <> cls <> " &" <> num fid) ls
        instance' v = obj 1 "1001" ["PrefabInstance:", "  m_Modification:", "    x: " <> v]
        go' = obj 2 "1" ["GameObject:", "  m_PrefabInstance: {fileID: 1}"]
        script = obj 3 "114" ["MonoBehaviour:", "  m_GameObject: {fileID: 2}", "  m_EditorClassIdentifier: Game::DockButton"]
        (db, dout, dt) = (UnityFile [] [instance' "0", go'], UnityFile [] [], UnityFile [] [instance' "1", go', script])

    it "marks a field changed on both branches, between the branch names" $ do
      let (b, o, t) = (player "Player" "0", player "A" "0", player "B" "0")
      text (marked ("mine", "yours") o t (mergeUnity b o t)) `shouldBe` B.unlines
        [ "%YAML 1.1", "--- !u!1 &100", "GameObject:"
        , "<<<<<<< mine (conflict 1)", "  m_Name: A", "=======", "  m_Name: B", ">>>>>>> yours", "  m_X: 0" ]

    it "puts back what one branch deleted, with what the other added onto it" $ do
      let out = text (marked ("mine", "yours") dout dt (mergeUnity db dout dt))
      keep "ours" out `shouldBe` ""
      fmap (map objId . fileObjects) (parseUnity ("%YAML 1.1\n" <> keep "theirs" out)) `shouldBe` Right [1, 2, 3]

    it "brings back a stripped stand-in one side dropped and the result still uses" $ do
      let stand = object 2 "--- !u!114 &2 stripped" ["MonoBehaviour:", "  m_PrefabInstance: {fileID: 1}"]
          inst = object 1 "--- !u!1001 &1" ["PrefabInstance:", "  m_Modification:", "    x: 0"]
          user ref = object 5 "--- !u!114 &5" ["MonoBehaviour:", "  engine: {fileID: " <> num (ref :: FileId) <> "}"]
          (b, o, t) = (UnityFile [] [inst, stand], UnityFile [] [inst, stand, user 2], UnityFile [] [inst])
      mergeUnity b o t `shouldBe` (UnityFile [] [inst, stand, user 2], [])
      -- Not when its prefab instance is gone from the result too.
      fst (mergeUnity (UnityFile [] [inst, stand]) (UnityFile [] [inst, stand, user 2]) (UnityFile [] []))
        `shouldBe` UnityFile [] [user 2]

    it "puts back between markers what one side deleted and the other still uses" $ do
      let thing = obj 2 "1" ["GameObject:", "  m_Name: Engine"]
          user = obj 5 "114" ["MonoBehaviour:", "  engine: {fileID: 2}"]
          (b, o, t) = (UnityFile [] [thing], UnityFile [] [thing, user], UnityFile [] [])
          (merged, conflicts) = mergeUnity b o t
          out = text (marked ("mine", "yours") o t (merged, conflicts))
      conflicts `shouldBe` [DanglingRef 5 "engine" 2]
      fmap (map objId . fileObjects) (parseUnity ("%YAML 1.1\n" <> keep "ours" out)) `shouldBe` Right [2, 5]
      keep "theirs" out `shouldBe` ""

    it "names the object, gives its line and each branch's value" $ do
      let (b, o, t) = (player "Player" "0", player "A" "0", player "B" "0")
          (merged, conflicts) = mergeUnity b o t
          (_, lineOf, _) = withMarkers ("feature", "origin/main") o t merged conflicts
      report (const id) ("feature", "origin/main") lineOf b o t merged (zip [1 ..] conflicts) `shouldBe`
        [ "1. A (GameObject &100), line 4"
        , "   m_Name changed on both branches" ]

    it "settles a broken reference inside the deletion block it comes from" $ do
      let (merged, conflicts) = mergeUnity db dout dt
          (_, lineOf, settled) = withMarkers ("feature", "main") dout dt merged conflicts
          shown = [ nc | nc@(n, _) <- zip [1 ..] conflicts, n `notElem` settled ]
      conflicts `shouldBe` [DeletedByUs 1, DanglingRef 3 "m_GameObject" 2]
      report (const id) ("feature", "main") lineOf db dout dt merged shown `shouldBe`
        [ "1. PrefabInstance &1, line 1"
        , "   deleted on feature, changed on main" ]

    it "names what a broken reference points to and the conflict it comes from" $ do
      let (merged, conflicts) = mergeUnity db dout dt
          numbered = zip [1 ..] conflicts
      report (const id) ("feature", "main") Map.empty db dout dt merged numbered `shouldBe`
        [ "1. PrefabInstance &1"
        , "   deleted on feature, changed on main"
        , "2. DockButton (MonoBehaviour &3)"
        , "   m_GameObject points to missing &2, deleted on feature (see 1)" ]

-- | A one-object scene: a GameObject with a name and an x position.
player :: B.ByteString -> B.ByteString -> UnityFile
player name x = UnityFile ["%YAML 1.1"]
  [object 100 "--- !u!1 &100" ["GameObject:", "  m_Name: " <> name, "  m_X: " <> x]]

-- | A one-object scene: a Transform with the given children.
parent :: [Int] -> UnityFile
parent kids = UnityFile [] [object 1 "--- !u!4 &1"
  ("Transform:" : "  m_Children:" : [ "  - {fileID: " <> num k <> "}" | k <- kids ])]

-- | A one-object scene: a prefab instance overriding the given properties.
prefab :: [(B.ByteString, B.ByteString)] -> UnityFile
prefab overrides = UnityFile [] [object 1 "--- !u!1001 &1" (
  [ "PrefabInstance:", "  m_Modification:", "    serializedVersion: 3", "    m_Modifications:" ]
  ++ concat [ [ "    - target: {fileID: 5, guid: abc, type: 3}", "      propertyPath: " <> p
              , "      value: " <> v, "      objectReference: {fileID: 0}" ] | (p, v) <- overrides ]
  ++ [ "    m_RemovedComponents: []", "  m_SourcePrefab: {fileID: 1, guid: abc, type: 3}" ])]

-- | Small random scenes with few fileIds and few field names, so that
-- repeated ids, repeated fields, clashes and broken references all happen.
newtype Scene = Scene UnityFile deriving Show

instance Arbitrary Scene where
  arbitrary = Scene . UnityFile ["%YAML 1.1"] <$> listOf randomObject
    where
      randomObject = do
        fid <- choose (1, 6)
        cls <- elements ["1", "4"]
        body <- listOf (elements
          [ "  a: 1", "  a: 2", "  b: 1", "  m_Father: {fileID: 2}", "  m_Children:", "  m_Children: []"
          , "  - {fileID: 3}", "  - {fileID: 9}", "    deep: 1" ])
        pure (object fid ("--- !u!" <> cls <> " &" <> num fid) ("GameObject:" : body))

-- | The sample scene: a player (GameObject 100 and its Transform 200). Ours
-- renames it and adds a camera; theirs moves it and adds a light.
baseText, oursText, theirsText :: B.ByteString
baseText = B.unlines
  [ "%YAML 1.1"
  , "%TAG !u! tag:unity3d.com,2011:"
  , "--- !u!1 &100"
  , "GameObject:"
  , "  m_Name: Player"
  , "  m_Component:"
  , "  - component: {fileID: 200}"
  , "--- !u!4 &200"
  , "Transform:"
  , "  m_GameObject: {fileID: 100}"
  , "  m_LocalPosition: {x: 0, y: 0, z: 0}"
  , "  m_Father: {fileID: 0}" ]
oursText = B.unlines
  [ "%YAML 1.1"
  , "%TAG !u! tag:unity3d.com,2011:"
  , "--- !u!1 &100"
  , "GameObject:"
  , "  m_Name: Hero"
  , "  m_Component:"
  , "  - component: {fileID: 200}"
  , "--- !u!4 &200"
  , "Transform:"
  , "  m_GameObject: {fileID: 100}"
  , "  m_LocalPosition: {x: 0, y: 0, z: 0}"
  , "  m_Father: {fileID: 0}"
  , "--- !u!1 &300"
  , "GameObject:"
  , "  m_Name: Camera"
  , "  m_Component:"
  , "  - component: {fileID: 301}"
  , "--- !u!4 &301"
  , "Transform:"
  , "  m_GameObject: {fileID: 300}"
  , "  m_LocalPosition: {x: 0, y: 5, z: -10}"
  , "  m_Father: {fileID: 0}" ]
theirsText = B.unlines
  [ "%YAML 1.1"
  , "%TAG !u! tag:unity3d.com,2011:"
  , "--- !u!1 &100"
  , "GameObject:"
  , "  m_Name: Player"
  , "  m_Component:"
  , "  - component: {fileID: 200}"
  , "--- !u!4 &200"
  , "Transform:"
  , "  m_GameObject: {fileID: 100}"
  , "  m_LocalPosition: {x: 3, y: 0, z: 0}"
  , "  m_Father: {fileID: 0}"
  , "--- !u!1 &400"
  , "GameObject:"
  , "  m_Name: Light"
  , "  m_Component:"
  , "  - component: {fileID: 401}"
  , "--- !u!4 &401"
  , "Transform:"
  , "  m_GameObject: {fileID: 400}"
  , "  m_LocalPosition: {x: 0, y: 10, z: 0}"
  , "  m_Father: {fileID: 0}" ]
