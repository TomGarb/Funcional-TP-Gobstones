module Library where
import PdePreludat
import Control.Arrow (Arrow(second))

doble :: Number -> Number
doble numero = numero + numero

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
    celdas :: [Celda],
    cabezal :: Cabezal
}deriving (Show, Eq)

--Agregue un contador a la estructura bolitas, ademas las inicialice en 0 en la funcion de inic de celda
crearCelda :: Ubicacion -> Celda
crearCelda ubicacion1 = UnaCelda {ubicacion=ubicacion1 , bolitas=[]}

iniciarCeldas tamanio =map crearCelda ([(x,y)|x<-[1..fst tamanio] , y<-[1..snd tamanio]])

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = UnTablero {filas=fst tamanio , columnas=snd tamanio, celdas=iniciarCeldas tamanio ,cabezal=(1,1)}

--Funcion poner

agarrarCelda :: Tablero -> Celda
agarrarCelda tablero = head [ celda | celda <- (celdas tablero), ubicacion celda == (cabezal tablero)]

--Devuelve la celda con la lista de bolitas ya modificada, VERIFICADA ANDA BIEN
modificarCelda :: Celda -> Bolita -> Celda
modificarCelda celda bolita = celda{bolitas = ( (bolitas celda) ++ [bolita] )}

--Devuelve true si NO es la celda a actualizar
noEsLaCelda :: Celda -> Celda -> Bool
noEsLaCelda celdaOriginal celda 
    |(ubicacion celdaOriginal) == (ubicacion celda) = False
    |otherwise = True

--Devuelve la lista original reemplazando la celda actual (la del cabezal) con la celda actualizada
devolverListaDeCeldasModificada :: [Celda] -> Celda -> Tablero -> [Celda]
devolverListaDeCeldasModificada lstCeldas celdaAct tablero = (filter ( noEsLaCelda (agarrarCelda tablero) ) lstCeldas) ++ [celdaAct]

--VERIFICADA ANDA PERFECTO
ponerBolita :: Bolita -> Tablero -> Tablero
ponerBolita bolita tablero = tablero{celdas = devolverListaDeCeldasModificada ( celdas tablero ) ( modificarCelda (agarrarCelda tablero) bolita) tablero }

tablerito= UnTablero {filas = 2, columnas = 2, celdas = [UnaCelda {ubicacion = (1,1), bolitas = [Rojo]},UnaCelda {ubicacion = (1,2), bolitas = []},UnaCelda {ubicacion = (2,1), bolitas = []},UnaCelda {ubicacion = (2,2), bolitas = []}], cabezal = (1,1)}
