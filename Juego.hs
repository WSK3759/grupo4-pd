module Juego ( 
    cargarFase
    , actualizarFrameIO
    ) where

import Mundo
import Nivel (ErrorNivel(..))
import Jugador (vidas, puntuacion)
import Tipos (EstadoJuego(..))
import Sprites (cargarSprites)
import Ficheros
import Partida (Partida(..), Entrada(..))

import Control.Exception ()

-- TAREA 4 - BQ4 - SUBTAREA 10: 
-- 3. cargarFase -> Carga un nivel, sus sprites y construye su mundo
cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do
    resultado <- cargarNivel (rutaNivel n)

    case resultado of
        Left err -> return (Left err)
        Right nd -> do
            ss <- cargarSprites n nd
            return (Right (construirMundo n nd v p ss))

-- Func Auxiliar: registrarFinal -> Registra la puntuación final y marca el mundo como registrado
registrarFinal :: String -> Mundo -> IO Mundo
registrarFinal nombre m = do
    _ <- registrarPuntuacion ficheroLeaderboard (Entrada nombre (puntuacion (jugadorM m)))
    return (m { registradaM = True })

-- Func Auxiliar: Intenta avanzar al siguiente nivel o finalizar la partida
avanzarNivel :: String -> Mundo -> IO Mundo
avanzarNivel nombre m = do
    let siguiente = nivelNum m + 1
        v = vidas (jugadorM m)
        p = puntuacion (jugadorM m)

    resultado <- cargarFase siguiente v p

    case resultado of
        Right nuevoMundo -> do
            guardarPartida ficheroPartida
                (Partida siguiente v p)
            return nuevoMundo

        Left (ErrorFichero _) -> do
            putStrLn "¡Has completado todos los niveles!"
            registrarFinal nombre m

        Left err -> do
            putStrLn ("Error: " ++ show err)
            registrarFinal nombre m

-- 4. actualizarFrameIO -> Actualiza un fotograma y gestiona las operaciones de IO del juego
actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0
    | registradaM m = return m
    | estadoM m == NivelCompletado = avanzarNivel nombre m
    | estadoM m == GameOver = registrarFinal nombre m
    | otherwise = return m
    where
        m = actualizarMundo dt m0
