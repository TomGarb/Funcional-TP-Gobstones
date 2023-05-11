module Library where
import PdePreludat
import Control.Arrow (Arrow(second))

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

crearCelda ubicacion1 = UnaCelda {ubicacion=ubicacion1 , bolitas=[]}

iniciarCeldas tamanio =map crearCelda ([(x,y)|x<-[1..fst tamanio] , y<-[1..snd tamanio]])

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = UnTablero {filas=fst tamanio , columnas=snd tamanio, celda=iniciarCeldas tamanio ,cabezal=(1,1)}


encontrarCelda cabezal x= cabezal==x

agarrarCelda tablero= find (encontrarCelda (cabezal tablero)) (map ubicacion (celda tablero))

--ponerBolita bolita tablero = agarrarCelda(tablero)