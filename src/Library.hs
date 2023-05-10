module Library where
import PdePreludat

doble :: Number -> Number
doble numero = numero + numero

{- data Bolita= UnaBolita{
    color :: Color
-}

type Fila = Number
type Columna = Number

type Ubicacion = (Fila,Columna)
type Tamanio = (Fila,Columna)

data Bolita = Rojo | Azul | Verde | Negro deriving (Show, Eq)

data Direccion = Norte | Sur | Este | Oeste deriving (Show, Eq)

type Cabezal = Ubicacion 

data Celda = UnaCelda{
    ubicacion :: Ubicacion,
    bolitas :: [Bolita]
}deriving (Show, Eq)

data Tablero = UnTablero{
    filas :: Number,
    columnas :: Number,
    celda :: [Celda],
    cabezal :: Cabezal
}deriving (Show, Eq)

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = --blablablabla--

