module WorkspaceDocSpec (spec) where

import NoodleOS.Prelude
import Data.Aeson (Value (..), FromJSON (..), withObject, (.:), object, (.=), eitherDecodeFileStrict)
import NoodleOS.Server.WorkspaceDoc (mergeStored, mergeDocs, isDoc, compareJson)
import Test.Hspec


-- | One case of js/test/fixtures/workspace-merge.json: two docs and what the
-- TypeScript merge made of them.
data Case = Case Value Value Value

instance FromJSON Case where
  parseJSON = withObject "case" \o -> Case <$> o .: "a" <*> o .: "b" <*> o .: "merged"


spec :: Spec
spec = do
  describe "mergeDocs" do
    it "agrees with the TypeScript merge on every fixture, in both orders" do
      cases <- eitherDecodeFileStrict "../js/test/fixtures/workspace-merge.json"
                 >>= either (fail . ("cannot read the merge fixtures: " <>)) pure
      length (cases :: [Case]) `shouldSatisfy` (>= 50)
      for_ (zip [0 :: Int ..] cases) \(n, Case a b merged) -> do
        (n, mergeDocs a b) `shouldBe` (n, merged)
        (n, mergeDocs b a) `shouldBe` (n, merged)

  describe "mergeStored" do
    let doc wall name = object
          [ "version" .= (2 :: Int)
          , "workspaces" .= object
              [ "w" .= object
                  [ "name" .= object
                      [ "value" .= (name :: Text)
                      , "stamp" .= object ["wall" .= (wall :: Int), "counter" .= (0 :: Int), "replica" .= ("r" :: Text)]
                      ]
                  ]
              ]
          ]
        v1 = object ["version" .= (1 :: Int), "workspaces" .= ([] :: [Value])]

    it "stores the first push as is" do
      mergeStored Nothing (doc 1 "a") `shouldBe` doc 1 "a"

    it "keeps the newer register whichever side it comes from" do
      mergeStored (Just (doc 2 "new")) (doc 1 "old") `shouldBe` doc 2 "new"
      mergeStored (Just (doc 1 "old")) (doc 2 "new") `shouldBe` doc 2 "new"

    it "keeps a doc over a push from old code (v1), and lets a doc replace v1" do
      mergeStored (Just (doc 1 "a")) v1 `shouldBe` doc 1 "a"
      mergeStored (Just v1) (doc 1 "a") `shouldBe` doc 1 "a"

    it "recognises docs" do
      isDoc (doc 1 "a") `shouldBe` True
      isDoc v1 `shouldBe` False
      isDoc (object ["version" .= (2 :: Int), "windows" .= ([] :: [Value])]) `shouldBe` False

  describe "compareJson" do
    it "orders strings by UTF-16 code units, like JavaScript" do
      compareJson (String "\x1F600") (String "\xFFFF") `shouldBe` LT
      compareJson (String "a") (String "ab") `shouldBe` LT

    it "orders by kind first: null < false < true < number < string < array < object" do
      let ordered = [Null, Bool False, Bool True, Number 0, String "", Array mempty, object []]
      and (zipWith (\x y -> compareJson x y == LT) ordered (drop 1 ordered)) `shouldBe` True
