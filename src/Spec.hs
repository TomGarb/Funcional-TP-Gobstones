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
      cantFilas (inicializarTablero (2,2)) `shouldBe` 2
      cantColumnas (inicializarTablero (2,2)) `shouldBe` 2
      cabezal (inicializarTablero (2,2)) `shouldBe` (1,1)
  describe "Punto 3" $ do
    it "El cabezal se mueve al Este y al Norte" $ do
     cabezal (mover Este tablerito) `shouldBe` (1,2)
     cabezal (mover Norte tablerito) `shouldBe` (1,1)
    it "Las bolitas se agregan correctamente" $ do
     hayBolita Rojo (poner Rojo tablerito) `shouldBe` True
    it "Las bolitas se sacan correctamente" $ do
     hayBolita Rojo (sacar Rojo tablerito4) `shouldBe` False
  describe "Punto 5" $ do
    it "El cabezal no se cae del tablero" $ do
      puedeMoverse Sur tablerito `shouldBe` True
      puedeMoverse Norte tablerito `shouldBe` False
      puedeMoverse Oeste tablerito `shouldBe` False
    it "Hay bolita roja en el tablero" $ do
      hayBolita Rojo tablerito4 `shouldBe` True
    it "Las bolitas se cuentan bien" $ do
      cantidadDeBolitas Verde tablerito3 `shouldBe` 1

      