-- Máquina de estados inmutable: las reglas no dependen de la interfaz gráfica.
module Juego
  ( EstadoJuego(..), Evento(..), estadoInicial, validar, puntosPor
  , responder, transicion
  ) where

import Data.Char (isSpace, ord, toUpper)
import System.Random (mkStdGen)
import Retos (Dificultad(..), Reto(..), generarReto, pistaSegunError)

data EstadoJuego = EstadoJuego
  { nivel      :: Int
  , puntaje    :: Int
  , racha      :: Int
  , retoActual :: Maybe Reto
  , historial  :: [Bool]
  } deriving Show

data Evento = NuevoReto | EnviarRespuesta String | PedirPista deriving Show

estadoInicial :: EstadoJuego
estadoInicial = EstadoJuego 1 0 0 Nothing []

-- La composición elimina espacios y normaliza mayúsculas antes de comparar.
validar :: Reto -> String -> Bool
validar reto respuesta = normalizar (mensajeOriginal reto) == normalizar respuesta
  where
    normalizar :: String -> String
    normalizar = map toUpper . filter (not . isSpace)

puntosPor :: Dificultad -> Int
puntosPor Facil = 10
puntosPor Medio = 25
puntosPor Dificil = 50

-- Se calcula la bonificación con la racha tras sumar el acierto: 3, 6, etc.
-- Sin reto no hay una dificultad ni una respuesta evaluable y se deja intacto.
responder :: Bool -> EstadoJuego -> EstadoJuego
responder acierto estado = case retoActual estado of
  Nothing -> estado
  Just reto
    | acierto ->
        let nuevaRacha = racha estado + 1
            nuevosPuntos = puntaje estado + puntosPor (dificultad reto) * (1 + nuevaRacha `div` 3)
            nuevoNivel = subirNivel (nivel estado) nuevosPuntos
        in estado { nivel = nuevoNivel, puntaje = nuevosPuntos
                  , racha = nuevaRacha, historial = historial estado ++ [True] }
    | otherwise -> estado { racha = 0, historial = historial estado ++ [False] }

-- Se pueden superar varios umbrales con una sola respuesta.
subirNivel :: Int -> Int -> Int
subirNivel nivelActual puntos
  | toInteger puntos >= toInteger nivelActual * 100 = subirNivel (nivelActual + 1) puntos
  | otherwise = nivelActual

-- Convención de dificultad: niveles 1-2, 3-4 y 5 o superiores.
dificultadParaNivel :: Int -> Dificultad
dificultadParaNivel n
  | n <= 2 = Facil
  | n <= 4 = Medio
  | otherwise = Dificil

-- La firma obligatoria no permite recibir aleatoriedad externa. Derivamos una
-- semilla reproducible del estado, incluido el reto anterior si existe. No es
-- aleatoriedad de IO: estados idénticos producen siempre el mismo resultado.
semillaDelEstado :: EstadoJuego -> Int
semillaDelEstado estado =
  let datos = show (nivel estado, puntaje estado, racha estado, historial estado)
              ++ maybe "" textoCodificado (retoActual estado)
      paso :: Int -> Char -> Int
      paso acumulado caracter = (acumulado * 33 + ord caracter) `mod` 1000003
  in foldl paso 5381 datos

transicion :: Evento -> EstadoJuego -> (EstadoJuego, String)
transicion NuevoReto estado =
  let dificultadElegida = dificultadParaNivel (nivel estado)
      (reto, _) = generarReto dificultadElegida (mkStdGen (semillaDelEstado estado))
  in (estado { retoActual = Just reto }, "Nuevo reto preparado.")
transicion PedirPista estado = case retoActual estado of
  Nothing -> (estado, "Primero genera un reto.")
  Just reto -> (estado, pista reto)
transicion (EnviarRespuesta respuesta) estado = case retoActual estado of
  Nothing -> (estado, "Primero genera un reto.")
  Just reto
    | validar reto respuesta ->
        -- Quitar el reto resuelto impide volver a puntuar por la misma respuesta.
        ((responder True estado) { retoActual = Nothing }, "¡Correcto! Genera otro reto para continuar.")
    | otherwise ->
        (responder False estado, "Respuesta incorrecta. " ++
          pistaSegunError (codificacion reto) (mensajeOriginal reto) respuesta)
