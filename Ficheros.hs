module Ficheros
    ( ficheroPartida, ficheroLeaderboard, rutaNivel
    , leerLineas, cargarNivel, resumenNivel
    , guardarPartida, cargarPartida
    , leerLeaderboard, registrarPuntuacion
    ) where

import Control.Exception (catch, IOException)
import Data.Maybe (fromMaybe)
import qualified Data.Map as Map

import Matriz (conteoPorFila, dimensiones, metaAlcanzable)
import Nivel (NivelData(..), ErrorNivel(..), parsearNivelCompleto, enemigosDesdeMatriz)
import Partida (Partida, Entrada, serializarPartida, parsearPartida,
                serializarEntrada, parsearLeaderboard)
import Ranking (mejorPorJugador, ranking)

------------------------------------------------
-- Bloque 4 - Entrada/salida, sprites y bucle de juego (3.4 puntos)
------------------------------------------------

-- SUBTAREA 8 - Ficheros: niveles, partidas y puntuaciones (1.0 puntos)

-- Fichero donde se guarda la partida.
ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

-- Fichero donde se guarda la tabla de puntuaciones.
ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

-- rutaNivel
-- Ruta del fichero de un nivel a partir de su numero.
rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"


-- leerLineas
-- Lineas de un fichero sin '\r' (ficheros de Windows). Si no se puede leer,
-- devuelve Left con el mensaje de la excepcion (T12, p. 31). La lectura se
-- fuerza por completo dentro del catch (T12, p. 25: readFile es perezosa),
-- asi el fichero queda cerrado y se puede volver a escribir.
leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta = (Right <$> leer) `catch` manejador
    where
        leer = do
            contenido <- readFile ruta
            length contenido `seq` return (map (filter (/= '\r')) (lines contenido))
        manejador :: IOException -> IO (Either String [String])
        manejador e = return (Left (show e))

-- cargarNivel
-- Lee un fichero de nivel y lo interpreta. Lo impuro (leer) esta en
-- leerLineas; lo puro, en parsearNivelCompleto. Un fallo de lectura
-- es un ErrorFichero.
cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
    resultado <- leerLineas ruta
    return (either (Left . ErrorFichero) parsearNivelCompleto resultado)

-- lineasResumen (auxiliar, no exportada)
-- Las cinco lineas del resumen de un nivel (funcion pura).
lineasResumen :: NivelData -> [String]
lineasResumen nd =
    [ "Nivel: " ++ nombreNivel nd
    , "Tamaño: " ++ show filas ++ " filas x " ++ show columnas ++ " columnas"
    , "Celdas sólidas: " ++ show (sum (conteoPorFila m))
    , "Enemigos: " ++ show (Map.size (enemigosDesdeMatriz (enemigosData nd) m))
        ++ " (tipos: " ++ unwords (tiposEnemigo nd) ++ ")"
    , "Meta alcanzable desde (0,0): " ++ show (metaAlcanzable m (0, 0))
    ]
    where
        m               = matrizNivel nd
        (filas, columnas) = dimensiones m

-- resumenNivel
-- Imprime el resumen de un nivel o, si no se puede cargar, "Error: " y el error.
resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
    resultado <- cargarNivel ruta
    case resultado of
        Left err -> putStrLn ("Error: " ++ show err)
        Right nd -> mapM_ putStrLn (lineasResumen nd)

-- escribirSeguro (auxiliar, no exportada)
-- Escribe un texto en un fichero; si falla, avisa por pantalla y sigue,
-- para que un error de escritura no haga caer el programa.
escribirSeguro :: FilePath -> String -> IO ()
escribirSeguro ruta texto = writeFile ruta texto `catch` manejador
    where
        manejador :: IOException -> IO ()
        manejador e = putStrLn ("No se pudo escribir " ++ ruta ++ ": " ++ show e)

-- guardarPartida
-- Escribe una partida en un fichero, una linea por dato.
guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta p = escribirSeguro ruta (unlines (serializarPartida p))

-- cargarPartida
-- Lee una partida guardada; Nothing si el fichero no existe o es invalido.
cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
    resultado <- leerLineas ruta
    return (either (const Nothing) parsearPartida resultado)

-- leerLeaderboard
-- Lee la tabla de puntuaciones; vacia si el fichero no existe o es invalido.
leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
    resultado <- leerLineas ruta
    return (either (const []) (fromMaybe [] . parsearLeaderboard) resultado)

-- registrarPuntuacion
-- Anade una entrada a la tabla del fichero, conserva la mejor puntuacion de
-- cada jugador y las 10 mejores, reescribe el fichero y devuelve la tabla.
-- La tabla se lee entera antes de escribir (ver leerLineas).
registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta e = do
    tabla <- leerLeaderboard ruta
    let nueva = ranking 10 (mejorPorJugador (tabla ++ [e]))
    escribirSeguro ruta (unlines (map serializarEntrada nueva))
    return nueva
