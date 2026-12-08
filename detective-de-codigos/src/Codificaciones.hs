-- | Núcleo puro de conversión. Las entradas numéricas de Romano y Base20
-- se escriben en decimal; al decodificar se devuelve también texto decimal.
module Codificaciones
  ( Codificacion(..)
  , Resultado(..)
  , codificar
  , decodificar
  , habilitada
  ) where

import Data.Char (chr, isDigit, ord, toUpper)
import Data.List (foldl')
import Text.Read (readMaybe)

data Codificacion = Romano | Morse | ASCII | Base20 | Cesar Int
  deriving (Eq, Show)

data Resultado = Ok String | Error String
  deriving (Eq, Show)

-- | Interruptor de técnicas. Pon False para ocultarla del juego y del
-- conversor; vuelve a poner True para restaurarla. No borra su código.
habilitada :: Codificacion -> Bool
habilitada Romano    = True
habilitada Morse     = True
habilitada ASCII     = False
habilitada Base20    = True
habilitada (Cesar _) = False

-- | La selección por pattern matching mantiene separadas las técnicas.
codificar :: Codificacion -> String -> Resultado
codificar Romano texto = case numeroDecimal texto of
  Just n | n >= 1 && n <= 3999 -> Ok (romanoDesdeNumero n)
  _ -> Error "Romano requiere un entero decimal entre 1 y 3999."
codificar Morse texto = resultado (unwords <$> mapM caracterAMorse texto)
codificar ASCII texto = resultado (unwords <$> mapM caracterAAscii texto)
codificar Base20 texto = case numeroDecimal texto of
  Just n | n >= 0 -> Ok (base20DesdeNumero n)
  _ -> Error "Base20 requiere un entero decimal no negativo."
codificar (Cesar k) texto = Ok (desplazar (toInteger k) texto)

-- | Romanos se valida en su forma canónica; Morse usa / entre palabras.
decodificar :: Codificacion -> String -> Resultado
decodificar Romano texto =
  let entrada = map toUpper texto
      valor = valorRomano entrada
  in case valor of
       Just n | n >= 1 && n <= 3999 && romanoDesdeNumero n == entrada -> Ok (show n)
       _ -> Error "Número romano inválido o no canónico (intervalo I–MMMCMXCIX)."
decodificar Morse texto = resultado (mapM morseACaracter (words texto))
decodificar ASCII texto = resultado (mapM asciiACaracter (words texto))
decodificar Base20 texto = case numeroDesdeBase20 texto of
  Just n -> Ok (show n)
  Nothing -> Error "Base20 requiere dígitos 0–9 y A–J."
decodificar (Cesar k) texto = Ok (desplazar (negate (toInteger k)) texto)

resultado :: Either String String -> Resultado
resultado (Left mensaje) = Error mensaje
resultado (Right texto) = Ok texto

-- Se exige una secuencia decimal no vacía, sin signos ni otros símbolos.
numeroDecimal :: String -> Maybe Integer
numeroDecimal texto
  | not (null texto) && all esDigitoDecimal texto = readMaybe texto
  | otherwise = Nothing

esDigitoDecimal :: Char -> Bool
esDigitoDecimal c = isDigit c && c >= '0' && c <= '9'

tablaRomana :: [(Integer, String)]
tablaRomana = [(1000,"M"),(900,"CM"),(500,"D"),(400,"CD"),
               (100,"C"),(90,"XC"),(50,"L"),(40,"XL"),
               (10,"X"),(9,"IX"),(5,"V"),(4,"IV"),(1,"I")]

-- La recursividad consume el mayor símbolo disponible en cada paso.
romanoDesdeNumero :: Integer -> String
romanoDesdeNumero numero = recorrer numero tablaRomana
  where
    recorrer :: Integer -> [(Integer, String)] -> String
    recorrer _ [] = ""
    recorrer n ((valor, simbolo):resto)
      | n >= valor = simbolo ++ recorrer (n - valor) ((valor, simbolo):resto)
      | otherwise = recorrer n resto

valorLetraRomana :: Char -> Maybe Integer
valorLetraRomana c = lookup c [('I',1),('V',5),('X',10),('L',50),('C',100),('D',500),('M',1000)]

-- Primero calculamos el valor; la comparación con la forma generada descarta
-- combinaciones ilegales como IIV o IIII.
valorRomano :: String -> Maybe Integer
valorRomano [] = Nothing
valorRomano texto = calcular <$> mapM valorLetraRomana texto
  where
    calcular :: [Integer] -> Integer
    calcular [] = 0
    calcular [x] = x
    calcular (x:y:xs)
      | x < y = negate x + calcular (y:xs)
      | otherwise = x + calcular (y:xs)

tablaMorse :: [(Char, String)]
tablaMorse = zip (['A'..'Z'] ++ ['0'..'9'])
  [".-","-...","-.-.","-..",".","..-.","--.","....","..",".---",
   "-.-",".-..","--","-.","---",".--.","--.-",".-.","...","-",
   "..-","...-",".--","-..-","-.--","--..",
   "-----",".----","..---","...--","....-",".....","-....","--...","---..","----."]

-- Cada espacio es un token /; así se conservan espacios repetidos y extremos.
-- Las letras Morse se normalizan a mayúsculas, por ser un alfabeto sin caja.
caracterAMorse :: Char -> Either String String
caracterAMorse ' ' = Right "/"
caracterAMorse c
  | (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || esDigitoDecimal c =
      case lookup (toUpper c) tablaMorse of
        Just codigo -> Right codigo
        Nothing -> Left "Carácter no admitido en Morse."
  | otherwise = Left "Morse admite letras A–Z, dígitos y espacios."

morseACaracter :: String -> Either String Char
morseACaracter "/" = Right ' '
morseACaracter codigo = case lookup codigo [(valor, clave) | (clave, valor) <- tablaMorse] of
  Just c -> Right c
  Nothing -> Left ("Código Morse inválido: " ++ codigo)

caracterAAscii :: Char -> Either String String
caracterAAscii c
  | ord c >= 32 && ord c <= 126 = Right (show (ord c))
  | otherwise = Left "ASCII admite únicamente caracteres imprimibles entre 32 y 126."

asciiACaracter :: String -> Either String Char
asciiACaracter token = case numeroDecimal token of
  Just n | n >= 32 && n <= 126 -> Right (chr (fromInteger n))
  _ -> Left ("Código ASCII inválido: " ++ token)

digitosBase20 :: String
digitosBase20 = "0123456789ABCDEFGHIJ"

base20DesdeNumero :: Integer -> String
base20DesdeNumero 0 = "0"
base20DesdeNumero n = reverse (digitos n)
  where
    digitos :: Integer -> String
    digitos 0 = ""
    digitos x = let (cociente, resto) = x `divMod` 20
                in digitosBase20 !! fromInteger resto : digitos cociente

numeroDesdeBase20 :: String -> Maybe Integer
numeroDesdeBase20 [] = Nothing
numeroDesdeBase20 texto = do
  valores <- mapM valor (map toUpper texto)
  -- foldl' acumula el valor posicional sin desbordamiento de Integer.
  pure (foldl' (\acumulado digito -> acumulado * 20 + digito) 0 valores)
  where
    valor :: Char -> Maybe Integer
    valor c = lookup c (zip digitosBase20 [0..19])

-- Se utiliza Integer para que incluso minBound de Int pueda invertirse.
desplazar :: Integer -> String -> String
desplazar k = map desplazarCaracter
  where
    desplazarCaracter :: Char -> Char
    desplazarCaracter c
      | c >= 'A' && c <= 'Z' = rotarDesde 'A' c
      | c >= 'a' && c <= 'z' = rotarDesde 'a' c
      | otherwise = c
    rotarDesde :: Char -> Char -> Char
    rotarDesde inicio c = chr (ord inicio + fromInteger ((toInteger (ord c - ord inicio) + k) `mod` 26))
