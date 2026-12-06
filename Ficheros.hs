
module Ficheros
    ( ficheroPartida
    , ficheroLeaderboard
    , rutaNivel
    , leerLineas
    , cargarNivel
    , resumenNivel
    , guardarPartida
    , cargarPartida
    , leerLeaderboard
    , registrarPuntuacion
    ) where

import Control.Exception (catch, IOException)
import Data.Array (elems)
import qualified Data.Map as M

import Nivel
import Matriz
import Tipos
import Partida
import Ranking

ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

-- Devuelve la ruta de un nivel.
rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"

-- Gestiona los errores de lectura.
gestionarError :: IOException -> IO (Either String [String])
gestionarError e = return (Left (show e))

-- Lee las líneas de un fichero y elimina los caracteres '\r'.
leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta =
    (do
        contenido <- readFile ruta
        length contenido `seq`
            return (Right (map (filter (/= '\r')) (lines contenido)))
    ) `catch` gestionarError

-- Lee y analiza un fichero de nivel.
cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left err -> return (Left (ErrorFichero err))
        Right lineas -> return (parsearNivelCompleto lineas)

-- Muestra un resumen de un nivel.
resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
    resultado <- cargarNivel ruta
    case resultado of
        Left err ->
            putStrLn ("Error: " ++ show err)

        Right nd -> do
            let m = matrizNivel nd
                (filas, columnas) = dimensiones m
                solidos = sum (elems (conteoPorFila m))
                enemigos = length (posicionesDe esEnemigo m)
                tipos = unwords (tiposEnemigo nd)
                alcanzable = metaAlcanzable m (0,0)

            putStrLn ("Nivel: " ++ nombreNivel nd)
            putStrLn ("Tamaño: " ++ show filas ++ " filas x " ++ show columnas ++ " columnas")
            putStrLn ("Celdas sólidas: " ++ show solidos)
            putStrLn ("Enemigos: " ++ show enemigos ++ " (tipos: " ++ tipos ++ ")")
            putStrLn ("Meta alcanzable desde (0,0): " ++ show alcanzable)

-- Convierte una entrada del ranking en texto.
serializarEntrada :: Entrada -> String
serializarEntrada e =
    nombreJugador e ++ ";" ++ show (puntos e)

-- Guarda una partida en un fichero.
guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta p =
    writeFile ruta (unlines (serializarPartida p))

-- Carga una partida si existe y es válida.
cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left _ -> return Nothing
        Right lineas -> return (parsearPartida lineas)

-- Lee la tabla de puntuaciones.
leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left _ -> return []
        Right lineas ->
            case parsearLeaderboard lineas of
                Nothing -> return []
                Just entradas -> return entradas

-- Registra una puntuación y conserva las diez mejores.
registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta e = do
    anteriores <- leerLeaderboard ruta

    let mejores = mejorPorJugador (anteriores ++ [e])
        resultado = ranking 10 mejores

    writeFile ruta (unlines (map serializarEntrada resultado))

    return resultado
