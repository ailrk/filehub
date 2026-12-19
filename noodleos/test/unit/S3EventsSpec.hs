module S3EventsSpec (spec) where

import NoodleOS.Prelude
import NoodleOS.Storage.S3 (eventKeys)
import Test.Hspec


spec :: Spec
spec = describe "an S3 bucket's event notifications" do
  let event bucket key = "{\"Records\":[{\"eventName\":\"ObjectCreated:Put\",\"s3\":{\"bucket\":{\"name\":\"" <> bucket <> "\"},\"object\":{\"key\":\"" <> key <> "\",\"size\":3}}}]}"

  it "name the keys they're about, decoded" do
    eventKeys "photos" (txt_encode (event "photos" "2026/a+b%2Bc.jpg")) `shouldBe` ["2026/a b+c.jpg"]

  it "are read through an SNS topic too" do
    let wrapped = "{\"Type\":\"Notification\",\"Message\":" <> txt_pack (show (txt_unpack (event "photos" "x.txt"))) <> "}"
    eventKeys "photos" (txt_encode wrapped) `shouldBe` ["x.txt"]

  it "are about nothing when they're another bucket's, the test event, or not an event" do
    eventKeys "photos" (txt_encode (event "other" "x.txt"))                               `shouldBe` []
    eventKeys "photos" "{\"Service\":\"Amazon S3\",\"Event\":\"s3:TestEvent\"}"   `shouldBe` []
    eventKeys "photos" "hello"                                                            `shouldBe` []
