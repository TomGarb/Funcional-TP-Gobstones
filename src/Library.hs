module Library where
--module Visualizador where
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
si condicion sentencias tablero = alternativa condicion sentencias [] tablero

sino ::  Condicion -> [Sentencia] -> Sentencia
sino condicion sentencias tablero = si (not.condicion) sentencias tablero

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
tableroPrueba = inicializarTablero (3,3)
tablerito= inicializarTablero (2,2)
tablerito2 = poner Rojo (inicializarTablero (2,2))
tablerito3 = poner Verde tablerito2
tablerito4 = poner Rojo (inicializarTablero (4,4))
tablerito5 = poner Rojo (tablerito4)
celda = UnaCelda {ubicacion = (1,2), bolitas = []}



---------------------------------------
-- Interfaz para adaptar a cada solucion

--type Tablero = 
--type Celda = 

cantColumnas::Tablero -> Number
cantColumnas = columnas

cantFilas::Tablero -> Number
cantFilas = filas

bolitasDeColor :: Bolita -> Celda -> [Bolita]
bolitasDeColor bolita celda = filter (== bolita) (bolitas celda)

cantBolitas::Color -> Celda -> Number
cantBolitas color celda = length (bolitasDeColor color celda)

celdaEnPosicion :: (Number, Number) -> Tablero -> Celda
celdaEnPosicion (x,y) tablero = head [ celda | celda <- (celdas tablero), ubicacion celda == (x,y)]

celdaEn::Number->Number->Tablero->Celda
celdaEn fila columna tablero = celdaEnPosicion (columna,fila) tablero

type Color = Bolita
icono Rojo =  "R"
icono Negro = "N"
icono Verde = "V"
icono Azul =  "A"

---------------------------------------

salida:: Tablero -> IO ()
salida  = putStr.mostrarTablero

mostrarTablero:: Tablero -> String
mostrarTablero tablero = 
    espacios anchoEncabezado ++ lineaTitulo (cantColumnas tablero) ++ saltoLinea ++
    espacios anchoEncabezado ++ lineaSeparador (cantColumnas tablero) ++ saltoLinea ++
    concatMap (mostrarFila tablero) (reverse [1..cantFilas tablero]) ++
    espacios anchoEncabezado ++ lineaTitulo (cantColumnas tablero) ++ saltoLinea

borde :: String
borde = "|"
saltoLinea :: String
saltoLinea = "\n"
espacio :: String
espacio = " "
raya :: String
raya = "-"

anchoCelda :: Number
anchoCelda = 5
anchoColumna :: Number
anchoColumna = 2 * anchoCelda + 1
anchoEncabezado :: Number
anchoEncabezado = anchoCelda - 3

espacios :: Number -> String
espacios n = take n (cycle espacio)
rayas :: Number -> String
rayas n = take n (cycle raya)

encabezadoColumna :: Number -> String
encabezadoColumna n = mostrarCentrado (show n) anchoColumna ++ espacio

lineaTitulo :: Number -> String
lineaTitulo cant = espacio ++ concatMap encabezadoColumna [1.. cant] ++ espacio

fila f tablero = map (\c -> celdaEn f c tablero) [1.. cantColumnas tablero]

filas2 tablero = map (flip fila tablero) [1.. cantFilas tablero]

mostrarFila:: Tablero -> Number -> String
mostrarFila tablero f = 
    espacios anchoEncabezado ++ lineaBolitas Azul Negro celdas ++ saltoLinea ++
    espacios anchoEncabezado ++ lineaDescripcion Azul Negro celdas ++ saltoLinea ++
    mostrarCentrado (show f) anchoEncabezado ++ lineaBolitas Rojo Verde celdas ++ mostrarCentrado (show f) anchoEncabezado ++ saltoLinea ++
    espacios anchoEncabezado ++ lineaDescripcion Rojo Verde celdas ++ saltoLinea ++
    espacios anchoEncabezado ++ lineaSeparador (length celdas) ++ saltoLinea
        where celdas = filas2 tablero !! (f-1)
lineaBolitas color1 color2 celdas = borde ++ concatMap (mostrarDosBolitas color1 color2) celdas

mostrarDosBolitas :: Color -> Color -> Celda -> String
mostrarDosBolitas color1 color2 celda = mostrarBolita color1 celda ++ espacio ++ mostrarBolita color2 celda ++ borde 

mostrarBolita color celda 
 | cantBolitas color celda == 0 = espacios anchoCelda
 | otherwise = mostrarCentrado (icono color) anchoCelda

lineaDescripcion color1 color2 celdas = borde ++ concatMap (mostrarDosDescripciones color1 color2) celdas

mostrarDosDescripciones color1 color2 celda = mostrarDescripcion color1 celda ++ espacio ++ mostrarDescripcion color2 celda ++ borde

mostrarDescripcion color celda 
 | cantBolitas color celda == 0 = espacios anchoCelda
 | otherwise = mostrarCentrado (show (cantBolitas color celda)) anchoCelda

mostrarCentrado leyenda ancho = espacios (libre `div` 2) ++ leyenda ++ espacios (libre - libre `div` 2)
  where libre = ancho - length leyenda

lineaSeparador cant = borde ++ concatMap (const (rayas anchoColumna ++ borde)) [1..cant]