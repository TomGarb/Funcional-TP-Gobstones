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
    bolitas :: [(Bolita,Number)]
}deriving (Show, Eq)

data Tablero = UnTablero{
    filas :: Number,
    columnas :: Number,
    celdas :: [Celda],
    cabezal :: Cabezal
}deriving (Show, Eq)

--Agregue un contador a la estructura bolitas, ademas las inicialice en 0 en la funcion de inic de celda
crearCelda :: Ubicacion -> Celda
crearCelda ubicacion1 = UnaCelda {ubicacion=ubicacion1 , bolitas=[(Rojo,0),(Azul,0),(Verde,0),(Negro,0)]}

iniciarCeldas tamanio =map crearCelda ([(x,y)|x<-[1..fst tamanio] , y<-[1..snd tamanio]])

inicializarTablero :: Tamanio -> Tablero
inicializarTablero tamanio = UnTablero {filas=fst tamanio , columnas=snd tamanio, celdas=iniciarCeldas tamanio ,cabezal=(1,1)}

--Funcion poner
--encontrarCelda:: Cabezal -> Cabezal -> Bool
--encontrarCelda cabezal x = cabezal==x
agarrarCelda :: Tablero -> Celda
agarrarCelda tablero = head [ celda | celda <- (celdas tablero), ubicacion celda == (cabezal tablero)]

--Agrega 1 al cont de la tupla, VERIFICADA ANDA BIEN
sumarCont :: (Bolita,Number) -> (Bolita,Number)
sumarCont (bolita,cont) = (bolita,(cont+1))

--Devuelve lista de bolitas modificada sumandole 1 al contador, VERIFICADA ANDA BIEN
modificarListaDeBolitas :: [(Bolita,Number)] -> Bolita -> [(Bolita,Number)]
modificarListaDeBolitas lstBolitas bolita
    |bolita == Rojo = [sumarCont (head(lstBolitas)), last (take 2 lstBolitas) , head (drop 2 (take 3 lstBolitas)), last(lstBolitas)]
    |bolita == Azul = [head(lstBolitas) , sumarCont (last (take 2 lstBolitas)) , head (drop 2 (take 3 lstBolitas)) ,last lstBolitas]
    |bolita == Verde = [head(lstBolitas), last (take 2 lstBolitas) , sumarCont (head (drop 2 (take 3 lstBolitas)) ) , last lstBolitas]
    |otherwise = [head(lstBolitas), last (take 2 lstBolitas) , head (drop 2 (take 3 lstBolitas)) , sumarCont (last lstBolitas)]

--Devuelve la celda con la lista de bolitas ya modificada, VERIFICADA ANDA BIEN
modificarCelda :: Celda -> Bolita -> Celda
modificarCelda celda bolita = celda{bolitas = modificarListaDeBolitas (bolitas celda) bolita }

--FALTA TERMINAR!!, devuelve la lista original reemplazando la celda actual (la del cabezal) con la celda actualizada
devolverListaDeCeldasModificada :: [Celda] -> Celda -> [Celda]
devolverListaDeCeldasModificada lstCeldas celdaAct = []

--VERIFICAR DESPUES DE TERMINAR LA FUNCION devolverListaDeCeldasModificada, seguramente funcione bien
sumarContadorDeBolitas :: Tablero -> Bolita -> Tablero
sumarContadorDeBolitas tablero bolita = tablero{celdas = devolverListaDeCeldasModificada ( celdas tablero ) ( modificarCelda (agarrarCelda tablero) bolita) }

ponerBolita :: Bolita -> Tablero -> Tablero
ponerBolita bolita tablero = sumarContadorDeBolitas tablero bolita

tablerito= UnTablero {filas = 2, columnas = 2, celdas = [UnaCelda {ubicacion = (1,1), bolitas = [(Rojo,0),(Azul,0),(Verde,0),(Negro,0)]},UnaCelda {ubicacion = (1,2), bolitas = [(Rojo,0),(Azul,0),(Verde,0),(Negro,0)]},UnaCelda {ubicacion = (2,1), bolitas = [(Rojo,0),(Azul,0),(Verde,0),(Negro,0)]},UnaCelda {ubicacion = (2,2), bolitas = [(Rojo,0),(Azul,0),(Verde,0),(Negro,0)]}], cabezal = (1,1)}
