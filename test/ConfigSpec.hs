module ConfigSpec where

import Config (AppConfig (..), SuggestionsConfig (..), loadAppConfig)
import CustomPrelude
import Test.Syd (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "loadAppConfig" do
  it "loads the prod config, with the suggestions on" do
    config <- loadAppConfig "./resources/prod/config.yaml"
    ((.lookbackDays) <$> config.suggestions) `shouldBe` Just 14

  it "loads a config without a `suggestions` section" do
    config <- loadAppConfig "./resources/test-app-dir/config.yaml"
    config.suggestions `shouldBe` Nothing
