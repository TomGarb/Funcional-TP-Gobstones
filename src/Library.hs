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
type Condicion = Tablero -> Bool

crearCelda :: Ubicacion -> Celda
crearCelda ubicacion1 = UnaCelda {ubicacion=ubicacion1 , bolitas=[]}

iniciarCeldas tamanio =map crearCelda ([(x,y)|x<-[1..fst tamanio] , y<-[1..snd tamanio]])

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = UnTablero {filas=fst tamanio , columnas=snd tamanio, celdas=iniciarCeldas tamanio ,cabezal=(1,1)}

-- Funciones para mover

mover :: Direccion -> Sentencia
mover direccion tablero 
    | puedeMoverse direccion tablero = tablero{cabezal = moverCabezal direccion (cabezal tablero)}
    | otherwise = tablero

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
    | hayBolita bolita tablero = tablero{celdas = devolverListaDeCeldasModificada ( celdas tablero ) ( sacarBolita (agarrarCelda tablero) bolita) tablero }
    | otherwise = tablero

agregarNBolitasDelMismoColor :: Number -> Bolita -> [Bolita] -> [Bolita]
agregarNBolitasDelMismoColor n bolita lstAcortada
    |n == 0 = lstAcortada
    |otherwise = agregarNBolitasDelMismoColor (n-1) bolita ( lstAcortada ++ [bolita] )

noEsLaBolita :: Bolita -> Bolita -> Bool
noEsLaBolita bolita bolita2
    |bolita == bolita2 = False
    |otherwise = True 

eliminarBolitaDeLaLista :: [Bolita] -> Bolita -> [Bolita]
eliminarBolitaDeLaLista lstBolitas bolita
    |length lstBolitas == 1 = []
    |otherwise = agregarNBolitasDelMismoColor (length (filter (bolita==) lstBolitas) - 1) bolita (filter (noEsLaBolita bolita) lstBolitas )

sacarBolita :: Celda -> Bolita -> Celda
sacarBolita celda bolita = celda{bolitas = eliminarBolitaDeLaLista ( bolitas celda ) bolita } 

-- Punto 4

--condiciones y sentencias para probar
c1 tablero = elem Rojo (bolitas (agarrarCelda tablero))

sacarVerde = sacar Verde 
ponerNegro = poner Negro
ponerRojo = poner Rojo
ponerAzul = poner Azul
sacarRojo = sacar Rojo
sacarAzul = sacar Azul
sacarNegro = sacar Negro
ponerVerde = poner Verde

moverE = mover Este
moverO = mover Oeste
moverS = mover Sur
moverN = mover Norte

si :: Condicion -> [Sentencia] -> Sentencia
si condicion sentencias = alternativa condicion sentencias []

sino ::  Condicion -> [Sentencia] -> Sentencia
sino condicion  = si (not.condicion)

alternativa :: Condicion -> [Sentencia] -> [Sentencia] -> Sentencia
alternativa condicion unasSentencias otrasSentencias tablero
    | condicion tablero = programa unasSentencias tablero
    | otherwise = programa otrasSentencias tablero

repetir :: Number -> [Sentencia] -> Sentencia
repetir cantidad sentencias tablero
    | cantidad < 1 = tablero
    | otherwise = repetir (cantidad -1) sentencias (programa sentencias tablero)

mientras :: Condicion -> [Sentencia] -> Sentencia
mientras condicion sentencias tablero 
    | condicion tablero = mientras condicion sentencias (programa sentencias tablero)
    | otherwise = tablero

irAlBorde :: Direccion -> Sentencia
irAlBorde direccion  = mientras (puedeMoverse direccion) [(mover direccion)]

-- Punto 5
puedeMoverse :: Direccion -> Condicion
puedeMoverse direccion tablero = cabezalNoSaleDeTablero direccion (cabezal tablero) (filas tablero) (columnas tablero)

hayBolita :: Bolita -> Condicion
hayBolita bolita tablero = elem bolita (bolitas (agarrarCelda tablero))

cantidadDeBolitas :: Bolita -> Tablero -> Number
cantidadDeBolitas bolita tablero = length (filter (== bolita) (bolitas (agarrarCelda tablero)))

--Punto 6

programa :: [Sentencia] -> Sentencia
programa sentencias tablero = foldl (flip ($)) tablero sentencias

-- Punto 7

tableroPrueba = inicializarTablero (3,3)

codigo :: [Sentencia]
codigo = [moverN, 
    ponerNegro, 
    ponerNegro, 
    ponerAzul,
     moverN, 
    (repetir 15 [poner Rojo, poner Azul]),
    (alternativa (hayBolita Verde) [moverE, ponerNegro] [moverS, moverE, ponerAzul]),
    moverE, 
    (mientras ((<=9).(cantidadDeBolitas Verde)) [ponerVerde]), 
    ponerAzul]


-- Tableros de prueba
tablerito= inicializarTablero (2,2)
tablerito2 = poner Rojo (inicializarTablero (2,2))
tablerito3 = poner Verde tablerito2
tablerito4 = poner Rojo (inicializarTablero (4,4))
tablerito5 = poner Rojo (tablerito4)
celda = UnaCelda {ubicacion = (1,2), bolitas = []}
