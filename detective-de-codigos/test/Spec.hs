module Main (main) where

import Codificaciones
import Juego
import Retos
import System.Exit (exitFailure)
import System.Random (mkStdGen)
import Test.HUnit

-- Comprueba las dos operaciones sobre entradas representativas de su dominio.
idaYVuelta :: Codificacion -> String -> Assertion
idaYVuelta tecnica entrada =
  case codificar tecnica entrada of
    Error motivo -> assertFailure (show tecnica ++ ": " ++ motivo)
    Ok salida -> assertEqual (show tecnica ++ " con " ++ show entrada)
                             (Ok entrada) (decodificar tecnica salida)

retoEjemplo :: Dificultad -> Reto
retoEjemplo dif = Reto "HOLA" Morse ".... --- .-.. .-" "Pista" dif

pruebas :: Test
pruebas = TestList
  [ TestLabel "Romanos 1 a 3999" $ TestCase $
      mapM_ (idaYVuelta Romano . show) [1 .. 3999 :: Int]
  , TestLabel "Base 20" $ TestCase $
      mapM_ (idaYVuelta Base20 . show) ([0 .. 400] ++ [9999, 123456789] :: [Integer])
  , TestLabel "Morse letras, numeros y palabras" $ TestCase $
      mapM_ (idaYVuelta Morse) ["ABCDEFGHIJKLMNOPQRSTUVWXYZ", "0123456789", "HOLA MUNDO"]
  , TestLabel "ASCII imprimible" $ TestCase $
      idaYVuelta ASCII [' ' .. '~']
  , TestLabel "Cesar con distintas claves" $ TestCase $
      mapM_ (\k -> idaYVuelta (Cesar k) "Hola, Mundo 123!") [-55, -3, 0, 3, 7, 29]
  , TestLabel "Entradas incorrectas" $ TestCase $ do
      assertBool "romano fuera de rango" (esError (codificar Romano "4000"))
      assertBool "romano no canonico" (esError (decodificar Romano "IIII"))
      assertBool "morse invalido" (esError (decodificar Morse "......"))
      assertBool "ASCII fuera de rango" (esError (decodificar ASCII "31"))
      assertBool "base 20 invalida" (esError (decodificar Base20 "K"))
  , TestLabel "Validacion" $ TestCase $ do
      assertBool "acepta ignorando espacios y mayusculas" (validar (retoEjemplo Facil) " h o l a ")
      assertBool "rechaza otra respuesta" (not (validar (retoEjemplo Facil) "ADIOS"))
  , TestLabel "Puntos, racha y nivel" $ TestCase $ do
      let e = estadoInicial { nivel = 1, puntaje = 80, racha = 2, retoActual = Just (retoEjemplo Facil) }
          acierto = responder True e
          fallo = responder False e
      assertEqual "bonus al tercer acierto" 100 (puntaje acierto)
      assertEqual "racha incrementada" 3 (racha acierto)
      assertEqual "sube nivel" 2 (nivel acierto)
      assertEqual "fallo sin puntos" 80 (puntaje fallo)
      assertEqual "fallo reinicia racha" 0 (racha fallo)
  , TestLabel "Eventos sin reto" $ TestCase $ do
      let (sinReto, _) = transicion (EnviarRespuesta "X") estadoInicial
          (sinPista, _) = transicion PedirPista estadoInicial
          (nuevo, _) = transicion NuevoReto estadoInicial
      assertEqual "no puntua sin reto" 0 (puntaje sinReto)
      assertEqual "no puntua al pedir pista" 0 (puntaje sinPista)
      assertBool "nuevo reto disponible" (case retoActual nuevo of Just _ -> True; Nothing -> False)
  , TestLabel "Partida y proteccion contra respuestas repetidas" $ TestCase $ do
      let (e1, _) = transicion NuevoReto estadoInicial
      case retoActual e1 of
        Nothing -> assertFailure "No se creo el reto"
        Just reto -> do
          let (e2, _) = transicion (EnviarRespuesta "RESPUESTA INCORRECTA") e1
              (e3, pistaMostrada) = transicion PedirPista e2
              (e4, _) = transicion (EnviarRespuesta (mensajeOriginal reto)) e3
              (e5, _) = transicion (EnviarRespuesta (mensajeOriginal reto)) e4
              (e6, _) = transicion NuevoReto e5
          assertEqual "el fallo se registra" [False] (historial e2)
          assertEqual "se devuelve la pista" (pista reto) pistaMostrada
          assertEqual "se registra el acierto" [False, True] (historial e4)
          assertEqual "no se puntua otra vez" (puntaje e4) (puntaje e5)
          assertBool "se puede iniciar otro reto" (case retoActual e6 of Just _ -> True; Nothing -> False)
  , TestLabel "Retos de todas las dificultades" $ TestCase $
      mapM_ (\dif -> mapM_ (verificarReto dif) [1 .. 30]) [Facil, Medio, Dificil]
  ]

esError :: Resultado -> Bool
esError (Error _) = True
esError (Ok _) = False

verificarReto :: Dificultad -> Int -> Assertion
verificarReto dif semilla = do
  let (reto, _) = generarReto dif (mkStdGen semilla)
  assertEqual "dificultad" dif (dificultad reto)
  assertEqual "el reto se decodifica" (Ok (mensajeOriginal reto))
              (decodificar (codificacion reto) (textoCodificado reto))
  assertBool "respuesta original valida" (validar reto (mensajeOriginal reto))

main :: IO ()
main = do
  resultado <- runTestTT pruebas
  if errors resultado + failures resultado == 0 then pure () else exitFailure
