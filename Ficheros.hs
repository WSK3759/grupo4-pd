
module Ficheros
    ( ficheroPartida, ficheroLeaderboard, rutaNivel
    , leerLineas, cargarNivel
    , resumenNivel
    , guardarPartida, cargarPartida
    , leerLeaderboard
    , registrarPuntuacion
    , cargarNiveles
    ) where

import Control.Exception (IOException, catch)
import Nivel (ErrorNivel(..), NivelData(..), parsearNivelCompleto)

import Matriz (dimensiones, posicionesDe, metaAlcanzable)
import Tipos (esSolido, esEnemigo)

import Partida (Partida, Entrada(..), serializarPartida,
               parsearPartida, parsearLeaderboard)
import Ranking (mejorPorJugador, ranking)
-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO (3.4 puntos)
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 8 - FICHEROS: NIVELES, PARTIDAS Y PUNTUACIONES (1.0 puntos)
-- ---------------------------------------------------------------------

-- Nombres y rutas de los ficheros.

ficheroPartida :: FilePath
ficheroPartida = "partida.txt"

ficheroLeaderboard :: FilePath
ficheroLeaderboard = "leaderboard.txt"

rutaNivel :: Int -> FilePath
rutaNivel n = "levels/" ++ show n ++ "/nivel.txt"


-- Funcion: leerLineas
-- Lee las lineas de un fichero y elimina los retornos de carro.
-- Si no se puede leer, devuelve el mensaje de error.

-- Funcion auxiliar: gestionarError
-- Convierte un error de lectura en un resultado Left.

gestionarError :: IOException -> IO (Either String [String])
gestionarError e = return (Left (show e))


-- Funcion: leerLineas
-- Lee las lineas de un fichero y elimina los retornos de carro.

leerLineas :: FilePath -> IO (Either String [String])
leerLineas ruta = catch leer gestionarError
    where
        leer = do
            contenido <- readFile ruta
            length contenido `seq` return
                (Right (map (filter (/= '\r')) (lines contenido)))


-- Funcion: cargarNivel
-- Lee un fichero de nivel y comprueba que sea valido

cargarNivel :: FilePath -> IO (Either ErrorNivel NivelData)
cargarNivel ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left mensaje -> return (Left (ErrorFichero mensaje))
        Right lineas -> return (parsearNivelCompleto lineas)



-- ---------------------------------------------------------------------
-- BONUS - CARGA DE VARIOS NIVELES
-- ---------------------------------------------------------------------

-- Funcion: cargarNiveles
-- Carga varios niveles o devuelve el primer error.

cargarNiveles :: [FilePath] -> IO (Either ErrorNivel [NivelData])
cargarNiveles rutas =
    fmap sequence (mapM cargarNivel rutas)


-- Funcion: lineasResumen
-- Prepara las cinco lineas del resumen de un nivel.

lineasResumen :: NivelData -> [String]
lineasResumen nivel =
    [ "Nivel: " ++ nombreNivel nivel
    , "Tamaño: " ++ show f ++ " filas x " ++ show c ++ " columnas"
    , "Celdas sólidas: " ++ show solidas
    , "Enemigos: " ++ show enemigos ++ " (tipos: " ++ tipos ++ ")"
    , "Meta alcanzable desde (0,0): " ++ show (metaAlcanzable m (0,0))
    ]
    where
        m = matrizNivel nivel
        (f,c) = dimensiones m
        solidas = length (posicionesDe esSolido m)
        enemigos = length (posicionesDe esEnemigo m)
        tipos = unwords (tiposEnemigo nivel)



-- Funcion: resumenNivel
-- Carga un nivel y muestra su resumen por pantalla.

resumenNivel :: FilePath -> IO ()
resumenNivel ruta = do
    resultado <- cargarNivel ruta
    case resultado of
        Left err -> putStrLn ("Error: " ++ show err)
        Right nivel -> mapM_ putStrLn (lineasResumen nivel)


-- Funcion: escribirSeguro
-- Escribe un texto en un fichero y controla los errores.

escribirSeguro :: FilePath -> String -> IO ()
escribirSeguro ruta texto = writeFile ruta texto `catch` manejador
    where
        manejador :: IOException -> IO ()
        manejador e =
            putStrLn ("No se pudo escribir " ++ ruta ++ ": " ++ show e)


-- Funcion: guardarPartida
-- Guarda los datos de una partida en un fichero

guardarPartida :: FilePath -> Partida -> IO ()
guardarPartida ruta partida =
    escribirSeguro ruta (unlines (serializarPartida partida))


-- Funcion: cargarPartida
-- Lee una partida guardada.
-- Devuelve Nothing si el fichero no existe o no es valido.

cargarPartida :: FilePath -> IO (Maybe Partida)
cargarPartida ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left _ -> return Nothing
        Right lineas -> return (parsearPartida lineas)


-- Funcion: leerLeaderboard
-- Lee las puntuaciones de un fichero.
-- Si no existe o es incorrecto, devuelve una lista vacia.

leerLeaderboard :: FilePath -> IO [Entrada]
leerLeaderboard ruta = do
    resultado <- leerLineas ruta
    case resultado of
        Left _ -> return []
        Right lineas ->
            case parsearLeaderboard lineas of
                Nothing -> return []
                Just entradas -> return entradas


-- Funcion: registrarPuntuacion
-- Guarda una nueva puntuacion, conservando la mejor de cada jugador
-- y las diez mejores de la tabla.

registrarPuntuacion :: FilePath -> Entrada -> IO [Entrada]
registrarPuntuacion ruta entrada = do
    anteriores <- leerLeaderboard ruta

    let mejores = ranking 10 (mejorPorJugador (entrada : anteriores))

    escribirSeguro ruta (unlines (map serializarEntrada mejores))
    return mejores


-- auxiliar: serializarEntrada
-- Convierte una entrada al formato nombre;puntos.

serializarEntrada :: Entrada -> String
serializarEntrada e = nombreJugador e ++ ";" ++ show (puntos e)

