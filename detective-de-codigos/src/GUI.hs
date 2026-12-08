-- | La interfaz solo traduce acciones a eventos y representa el estado puro.
module GUI (iniciarGUI, setup) where

import Control.Monad (void)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Text.Read (readMaybe)
import qualified Graphics.UI.Threepenny as UI
import Graphics.UI.Threepenny.Core

import Codificaciones (Codificacion(..), Resultado(..), codificar, decodificar, habilitada)
import Juego (EstadoJuego(..), Evento(..), estadoInicial, transicion)
import Retos (Reto(..))

iniciarGUI :: IO ()
iniciarGUI = startGUI defaultConfig setup

setup :: Window -> UI ()
setup ventana = do
  void $ return ventana # set title "Detective de Códigos"
  estadoRef <- liftIO $ newIORef estadoInicial
  modoRef <- liftIO $ newIORef False

  estadisticas <- UI.p
  encabezadoReto <- UI.p
  mensajeReto <- UI.pre
  respuesta <- UI.input # set (attr "placeholder") "Escribe el mensaje original"
  enviar <- UI.button # set text "Enviar"
  pedirPista <- UI.button # set text "Pista"
  nuevo <- UI.button # set text "Nuevo reto"
  retroalimentacion <- UI.p # set text "Pulsa Nuevo reto para empezar."
  pistaActual <- UI.p

  panelDetective <- UI.div #+
    [ element estadisticas
    , UI.h2 #+ [string "Modo detective"]
    , element encabezadoReto
    , element mensajeReto
    , element respuesta
    , element enviar
    , element pedirPista
    , element nuevo
    , element retroalimentacion
    , element pistaActual
    ]

  origen <- selector "Texto plano"
  destino <- selector "Morse"
  desplazamiento <- UI.input # set value "3"
    # set (attr "type") "number"
    # set (attr "aria-label") "Desplazamiento César"
  entrada <- UI.textarea # set (attr "rows") "5"
    # set (attr "placeholder") "Escribe el texto de entrada"
  convertir <- UI.button # set text "Convertir"
  resultado <- UI.pre
  panelConversor <- UI.div # set (attr "style") "display: none" #+
    (  [ UI.h2 #+ [string "Conversor libre"]
       , UI.p #+ [string "Origen: ", element origen]
       , UI.p #+ [string "Destino: ", element destino] ]
    ++ [ UI.p #+ [string "Desplazamiento César: ", element desplazamiento]
       | habilitada (Cesar 0) ]
    ++ [ element entrada
       , UI.p #+ [element convertir]
       , UI.strong #+ [string "Resultado"]
       , element resultado ] )
  cambiarModo <- UI.button # set text "Cambiar al conversor libre"
  void $ getBody ventana #+
    [ UI.h1 #+ [string "Detective de Códigos"]
    , element cambiarModo
    , element panelDetective
    , element panelConversor
    ]

  pintar estadoInicial estadisticas encabezadoReto mensajeReto

  -- El IORef es local a esta ventana; las reglas permanecen en 'transicion'.
  on UI.click nuevo $ const $ do
    void $ element pistaActual # set text ""
    void $ element respuesta # set value ""
    procesar estadoRef NuevoReto estadisticas encabezadoReto mensajeReto retroalimentacion
  on UI.click enviar $ const $ do
    textoRespuesta <- get value respuesta
    procesar estadoRef (EnviarRespuesta textoRespuesta) estadisticas encabezadoReto mensajeReto retroalimentacion
  on UI.click pedirPista $ const $ do
    -- La respuesta textual de la transición se muestra como pista actual.
    procesar estadoRef PedirPista estadisticas encabezadoReto mensajeReto pistaActual
  on UI.click cambiarModo $ const $ do
    esConversor <- liftIO $ atomicModifyIORef' modoRef (\actual -> (not actual, not actual))
    void $ element panelDetective # set (attr "style") (if esConversor then "display: none" else "display: block")
    void $ element panelConversor # set (attr "style") (if esConversor then "display: block" else "display: none")
    void $ element cambiarModo # set text (if esConversor then "Cambiar al modo detective" else "Cambiar al conversor libre")
  on UI.click convertir $ const $ do
    nombreOrigen <- get value origen
    nombreDestino <- get value destino
    kTexto <- get value desplazamiento
    contenido <- get value entrada
    let salida = convertirTexto nombreOrigen nombreDestino kTexto contenido
    void $ element resultado # set text (case salida of
      Ok contenidoConvertido -> contenidoConvertido
      Error errorConversion -> "Error: " ++ errorConversion)

-- La lista de opciones es la misma para ambos sentidos de conversión.
selector :: String -> UI Element
selector inicial = do
  campo <- UI.select #+ map opcion opcionesActivas
  void $ element campo # set value inicial
  return campo

opcionesActivas :: [String]
opcionesActivas = "Texto plano" : [nombre | (nombre, c) <- catalogo, habilitada c]
  where
    catalogo = [ ("Romano", Romano), ("Morse", Morse), ("ASCII", ASCII)
               , ("Base20", Base20), ("César", Cesar 0) ]

opcion :: String -> UI Element
opcion nombre = UI.option # set value nombre # set text nombre

pintar :: EstadoJuego -> Element -> Element -> Element -> UI ()
pintar estado estadisticas encabezado mensaje = do
  void $ element estadisticas # set text
    ("Nivel: " ++ show (nivel estado) ++ "   Puntos: " ++ show (puntaje estado)
      ++ "   Racha: " ++ show (racha estado) ++ "   Historial: "
      ++ unwords (map simbolo (historial estado)))
  case retoActual estado of
    Nothing -> do
      void $ element encabezado # set text "Sin reto activo"
      void $ element mensaje # set text ""
    Just reto -> do
      void $ element encabezado # set text
        ("Dificultad: " ++ show (dificultad reto) ++ "   Técnica: " ++ show (codificacion reto))
      void $ element mensaje # set text (textoCodificado reto)

simbolo :: Bool -> String
simbolo True = "✔"
simbolo False = "✘"

procesar :: IORef EstadoJuego -> Evento -> Element -> Element -> Element -> Element -> UI ()
procesar referencia evento estadisticas encabezado mensaje salida = do
  (estadoNuevo, aviso) <- liftIO $ atomicModifyIORef' referencia $ \estado ->
    let (siguiente, textoAviso) = transicion evento estado
    in (siguiente, (siguiente, textoAviso))
  pintar estadoNuevo estadisticas encabezado mensaje
  void $ element salida # set text aviso

-- Toda conversión pasa por texto plano: primero decodifica y después codifica.
convertirTexto :: String -> String -> String -> String -> Resultado
convertirTexto origen destino kTexto contenido =
  case desplazamientoNecesario of
    Nothing -> Error "El desplazamiento César debe ser un entero."
    Just k -> case (interpretar k origen, interpretar k destino) of
      (Nothing, _) -> Error "Selecciona un origen válido."
      (_, Nothing) -> Error "Selecciona un destino válido."
      (Just codigoOrigen, Just codigoDestino) ->
        case aplicarDecodificacion codigoOrigen contenido of
          Error mensaje -> Error mensaje
          Ok plano -> aplicarCodificacion codigoDestino plano
  where
    desplazamientoNecesario :: Maybe Int
    desplazamientoNecesario
      | origen == "César" || destino == "César" = readMaybe kTexto
      | otherwise = Just 3

-- Nothing interior representa texto plano; Nothing exterior, una opción inválida.
interpretar :: Int -> String -> Maybe (Maybe Codificacion)
interpretar _ "Texto plano" = Just Nothing
interpretar _ "Romano" = Just (Just Romano)
interpretar _ "Morse" = Just (Just Morse)
interpretar _ "ASCII" = Just (Just ASCII)
interpretar _ "Base20" = Just (Just Base20)
interpretar k "César" = Just (Just (Cesar k))
interpretar _ _ = Nothing

aplicarDecodificacion :: Maybe Codificacion -> String -> Resultado
aplicarDecodificacion Nothing = Ok
aplicarDecodificacion (Just codigo) = decodificar codigo

aplicarCodificacion :: Maybe Codificacion -> String -> Resultado
aplicarCodificacion Nothing = Ok
aplicarCodificacion (Just codigo) = codificar codigo
