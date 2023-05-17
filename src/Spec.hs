module Spec where
import PdePreludat
import Library
import Test.Hspec

correrTests :: IO ()
correrTests = hspec $ do
  describe "Test de Gobstones" $ do
    it "Se selecciona la celda del cabezal" $ do
     ubicacion (agarrarCelda tablerito) `shouldBe` (1,1)
  describe "Punto 2" $ do
    it "El tablero se inicia correctamente" $ do
      
    it "El cabezal se mueve al Este y al Norte" $ do
     cabezal (mover Este tablerito) `shouldBe` (1,2)
     cabezal (mover Norte tablerito) `shouldBe` (2,1)
    it "Se puede poner una bola roja al tablero" $ do
     hayBolita Rojo (poner Rojo tablerito) `shouldBe` True
    it "Se puede sacar una bolita del tablero" $ do
     hayBolita Rojo (sacar Rojo tablerito4) `shouldBe` False
   