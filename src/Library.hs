module Library where
import PdePreludat

doble :: Number -> Number
doble numero = numero + numero

type Color = String


{- data Bolita= UnaBolita{
    color :: Color
}
-}
data Celda = UnaCelda{
    
}

data Tablero = UnTablero{
    filas :: Number,
    columnas :: Number,
    celda :: Celda
}

data Cabezal = UnCabezal{
    direccion :: Direccion,

}
