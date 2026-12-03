module Main (main) where

import Data.List (isInfixOf)
import Test.Hspec
import Test.QuickCheck
import Unity.Merge
import Unity.Yaml

load :: FilePath -> IO UnityFile
load p = readFile ("test/fixtures/" ++ p) >>= either fail pure . parseUnity

main :: IO ()
main = hspec $ do
  describe "parse/render" $ do
    it "gives back the exact original text" $ do
      src <- readFile "test/fixtures/base.unity"
      fmap renderUnity (parseUnity src) `shouldBe` Right src

    it "reads fileIds from document headers" $ do
      f <- load "base.unity"
      map objId (fileObjects f) `shouldBe` [100, 200]

    it "accepts 'stripped' headers" $
      fmap (map objId . fileObjects) (parseUnity "--- !u!1 &7 stripped\nX:\n")
        `shouldBe` Right [7]

  describe "threeWay" $ do
    let tw = threeWay :: Maybe Int -> Maybe Int -> Maybe Int -> Either () (Maybe Int)
    it "no change keeps the value"      $ property $ \x -> tw x x x == Right x
    it "only theirs changed takes theirs" $ property $ \b t -> tw b b t == Right t
    it "only ours changed takes ours"   $ property $ \b o -> tw b o b == Right o
    it "same change on both sides"      $ property $ \b x -> tw b x x == Right x
    it "different changes conflict"     $ property $ \b o t ->
      o /= b && t /= b && o /= t ==> tw b o t == Left ()

  describe "mergeUnity on the sample scene" $ do
    it "merges both sides' edits and additions without conflict" $ do
      [b, o, t] <- mapM load ["base.unity", "ours.unity", "theirs.unity"]
      let (merged, conflicts) = mergeUnity b o t
          out = renderUnity merged
      conflicts `shouldBe` []
      map objId (fileObjects merged) `shouldBe` [100, 200, 300, 301, 400, 401]
      out `shouldSatisfy` ("m_Name: Hero" `isInfixOf`)
      out `shouldSatisfy` ("{x: 3, y: 0, z: 0}" `isInfixOf`)

    it "reports a conflict when both sides edit the same object" $ do
      b <- load "base.unity"
      let rename n = b { fileObjects = map (setName n) (fileObjects b) }
          setName n obj
            | objId obj == 100 = obj { objBody = ["GameObject:", "  m_Name: " ++ n] }
            | otherwise = obj
      snd (mergeUnity b (rename "A") (rename "B")) `shouldBe` [BothChanged 100]

    it "reports a dangling reference when ours deletes what theirs uses" $ do
      b <- load "base.unity"
      let ours   = b { fileObjects = filter ((/= 200) . objId) (fileObjects b) }
          theirs = b  -- untouched: object 100 still points to 200
      snd (mergeUnity b ours theirs) `shouldBe` [DanglingRef 100 200]
