module TomlSpec (spec) where

import NoodleOS.Prelude
import Test.Hspec
import Test.QuickCheck
import Text.Toml qualified as Toml


spec :: Spec
spec = describe "Text.Toml" do
  it "any string survives serialize and parse (e.g. a plugin's JavaScript source)" do
    property $ \(Src s) ->
      let doc = map_fromList [("source", Toml.TString s)]
      in roundTrip doc === Right doc

  it "strings that would end a raw multiline string early" do
    forM_ ["a\n\"\"\"b", "a\nb\"", "a\n\\n\\\"", "\n\"\"\"\n"] \s -> do
      let doc = map_fromList [("source", Toml.TString s)]
      roundTrip doc `shouldBe` Right doc


-- | Encode then parse; errors as text (TomlError has no Eq).
roundTrip :: Toml.TomlTable -> Either String Toml.TomlTable
roundTrip = either (Left . show) Right . Toml.parse . Toml.encode


-- | Text built from the characters that matter to TOML strings, plus some printable ones.
newtype Src = Src Text deriving Show

instance Arbitrary Src where
  arbitrary = Src . txt_pack <$> listOf (elements ("\"\\\n\t\r'abc {};" <> "é字"))
  shrink (Src t) = Src . txt_pack <$> shrink (txt_unpack t)
