-- Generación y pistas puras: el generador se recibe y se devuelve como valor.
module Retos
  ( Dificultad(..), Reto(..), generarReto, elegirTecnica, elegirPalabra
  , construirPista, pistaSegunError
  ) where

import Codificaciones (Codificacion(..), Resultado(..), codificar, habilitada)
import Data.Char (isAlpha, isDigit, isSpace, toUpper)
import System.Random (StdGen, randomR)


data Dificultad = Facil | Medio | Dificil deriving (Eq, Show, Ord)

data Reto = Reto
  { mensajeOriginal :: String
  , codificacion    :: Codificacion
  , textoCodificado :: String
  , pista           :: String
  , dificultad      :: Dificultad
  } deriving Show

-- Las listas no están vacías, por lo que el índice generado siempre es válido.
elegirTecnica :: Dificultad -> StdGen -> (Codificacion, StdGen)
elegirTecnica dificultadElegida generador =
  let candidatas = case dificultadElegida of
        Facil   -> [Romano, Morse]
        Medio   -> [Romano, Morse, ASCII, Cesar 3]
        Dificil -> [Base20, Cesar 7, ASCII, Morse]
      -- Si se desactivan todas las de un nivel, se usan las originales
      -- para no dejar la lista vacía (con lista vacía `!!` fallaría).
      tecnicas = case filter habilitada candidatas of
        [] -> candidatas
        activas -> activas
      (indice, siguiente) = randomR (0, length tecnicas - 1) generador
  in (tecnicas !! indice, siguiente)

-- Cada conjunto pertenece al dominio que admite la técnica correspondiente.
elegirPalabra :: Codificacion -> StdGen -> (String, StdGen)
elegirPalabra tecnica generador =
  let opciones = case tecnica of
        Romano -> ["12", "47", "99", "256", "1492", "2024", "3999"]
        Base20 -> ["0", "19", "20", "42", "127", "400", "2024"]
        Morse  -> ["HOLA", "SOS", "PISTA", "CODIGO", "TESORO", "MUNDO", "GATO"]
        ASCII  -> ["HOLA", "CLAVE", "MUNDO", "SOL", "TESORO", "LUZ", "GATO"]
        Cesar _ -> ["HOLA", "CLAVE", "MUNDO", "SOL", "TESORO", "LUZ", "GATO"]
      (indice, siguiente) = randomR (0, length opciones - 1) generador
  in (opciones !! indice, siguiente)

construirPista :: Codificacion -> String -> String
construirPista tecnica _ = case tecnica of
  Romano  -> "Busca letras I, V, X, L, C, D y M; responde con un número decimal."
  Morse   -> "Busca puntos, rayas y espacios; responde con letras o dígitos."
  ASCII   -> "Busca códigos numéricos decimales separados por espacios."
  Base20  -> "Busca dígitos del 0 al 9 y letras de la A a la J; responde en decimal."
  Cesar k -> "Cada letra se desplazó " ++ show k ++ " posiciones en el alfabeto."

-- Una pista adaptativa compara la respuesta con el original sin revelar este último.
pistaSegunError :: Codificacion -> String -> String -> String
pistaSegunError _ original respuesta
  | null limpio = "Escribe una respuesta antes de intentarlo."
  | length limpio /= length esperado = "La respuesta tiene una longitud distinta a la esperada."
  | map forma limpio == map forma esperado = "La longitud y el tipo de caracteres coinciden; revisa los símbolos."
  | otherwise = "La longitud coincide, pero revisa el tipo de caracteres."
  where
    normalizar :: String -> String
    normalizar = map toUpper . filter (not . isSpace)
    limpio = normalizar respuesta
    esperado = normalizar original
    forma :: Char -> Int
    forma c | isDigit c = 0
            | isAlpha c = 1
            | otherwise = 2

generarReto :: Dificultad -> StdGen -> (Reto, StdGen)
generarReto dificultadElegida generador =
  let (tecnica, g1) = elegirTecnica dificultadElegida generador
      (original, g2) = elegirPalabra tecnica g1
      -- El pattern matching hace explícito incluso el caso de error inesperado.
      codificado = case codificar tecnica original of
        Ok texto -> texto
        Error mensaje -> "Error al generar el reto: " ++ mensaje
      nuevo = Reto original tecnica codificado
                   (construirPista tecnica codificado) dificultadElegida
  in (nuevo, g2)
