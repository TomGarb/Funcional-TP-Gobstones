module Spec where
import PdePreludat
import Library
import Test.Hspec

correrTests :: IO ()
correrTests = hspec $ do
  describe "Test de Gobstones" $ do
    it "Mover" $ do
     cabezal (mover Este tablerito) `shouldBe` (2,1)
     cabezal (mover Sur tablerito) `shouldBe` (1,1)
    it "Poner" $ do
    hayBolita Rojo (poner Rojo tablerito) `shouldBe` True

