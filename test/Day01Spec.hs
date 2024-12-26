import Test.Hspec
import Test.Hspec.Runner (configFastFail, defaultConfig, hspecWith)

main :: IO ()
main = hspecWith defaultConfig {configFastFail = True} specs

specs :: Spec
specs = describe "My Test Suite" $ do
  describe "Function under test" $ do
    it "should satisfy some property" $ do
      -- Test case assertions go here
      True `shouldBe` True

    it "should handle a specific case" $ do
      -- Test case assertions go here
      let result = True
      result `shouldBe` True