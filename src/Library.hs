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

type Sentencia = Tablero -> Tablero

crearCelda :: Ubicacion -> Celda
crearCelda ubicacion1 = UnaCelda {ubicacion=ubicacion1 , bolitas=[]}

iniciarCeldas tamanio =map crearCelda ([(x,y)|x<-[1..fst tamanio] , y<-[1..snd tamanio]])

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = UnTablero {filas=fst tamanio , columnas=snd tamanio, celdas=iniciarCeldas tamanio ,cabezal=(1,1)}

-- Funciones para mover

mover :: Direccion -> Sentencia
mover direccion tablero 
    | puedoMover direccion tablero = tablero{cabezal = moverCabezal direccion (cabezal tablero)}
    | otherwise = tablero

puedoMover :: Direccion -> Tablero -> Bool
puedoMover direccion tablero = cabezalNoSaleDeTablero direccion (cabezal tablero) (filas tablero) (columnas tablero)

cabezalNoSaleDeTablero :: Direccion -> Cabezal -> Fila -> Columna -> Bool
cabezalNoSaleDeTablero direccion (x,y) filas columnas
    | direccion == Norte  = y < columnas
    | direccion == Este = x < filas
    | direccion == Oeste = x > 1
    | direccion == Sur = y > 1

moverCabezal :: Direccion -> Cabezal -> Cabezal
moverCabezal direccion (x,y)
    | direccion == Norte = (x,y+1)
    | direccion == Este = (x+1,y)
    | direccion == Oeste = (x-1,y)
    | direccion == Sur = (x,y-1)


--Funciones para realizar ponerBolita

poner :: Bolita -> Sentencia
poner bolita tablero = tablero{celdas = devolverListaDeCeldasModificada ( celdas tablero ) ( modificarCelda (agarrarCelda tablero) bolita) tablero }


agarrarCelda :: Tablero -> Celda
agarrarCelda tablero = head [ celda | celda <- (celdas tablero), ubicacion celda == (cabezal tablero)]

--Devuelve la celda con la lista de bolitas ya modificada, VERIFICADA ANDA BIEN
modificarCelda :: Celda -> Bolita -> Celda
modificarCelda celda bolita = celda{bolitas = ( bolita:(bolitas celda))}

--Devuelve true si NO es la celda a actualizar
noEsLaCelda :: Celda -> Celda -> Bool
noEsLaCelda celdaOriginal celda 
    |(ubicacion celdaOriginal) == (ubicacion celda) = False
    |otherwise = True

--Devuelve la lista original reemplazando la celda actual (la del cabezal) con la celda actualizada
devolverListaDeCeldasModificada :: [Celda] -> Celda -> Tablero -> [Celda]
devolverListaDeCeldasModificada lstCeldas celdaAct tablero = (filter ( noEsLaCelda (agarrarCelda tablero) ) lstCeldas) ++ [celdaAct]


-- Funciones para sacar

sacar :: Bolita -> Sentencia
sacar bolita tablero 
    | puedoSacar bolita tablero = tablero{celdas = devolverListaDeCeldasModificada ( celdas tablero ) ( sacarBolita (agarrarCelda tablero) bolita) tablero }
    | otherwise = tablero

sacarBolita :: Celda -> Bolita -> Celda
sacarBolita celda bolita = celda{bolitas = (bolitas celda)}



-- Ver condiciones despues
puedoSacar bolita tablero = True

tablerito= inicializarTablero (2,2)
tablerito2 = poner Rojo (inicializarTablero (2,2))
celda = UnaCelda {ubicacion = (1,2), bolitas = []}