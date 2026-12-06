
module Juego
    ( cargarFase, actualizarFrameIO
    ) where

import Nivel (ErrorNivel(..))

import Ficheros
    ( rutaNivel, cargarNivel, guardarPartida
    , registrarPuntuacion, ficheroPartida, ficheroLeaderboard
    )

import Sprites (cargarSprites)

import Mundo
    ( Mundo(..), construirMundo, actualizarMundo
    )

import Jugador (vidas, puntuacion)
import Partida (Partida(..), Entrada(..))
import Tipos (EstadoJuego(..))
-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 10 - EL JUEGO (1.65 puntos)
-- ---------------------------------------------------------------------

-- Funcion: cargarFase
-- Lee un nivel, carga sus sprites y construye el mundo.

cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do
    resultado <- cargarNivel (rutaNivel n)

    case resultado of
        Left err -> return (Left err)

        Right nivel -> do
            sprites <- cargarSprites n nivel
            return (Right (construirMundo n nivel v p sprites))


-- Funcion: actualizarFrameIO
-- Actualiza el mundo y gestiona el cambio de nivel
-- y el registro de puntuaciones.

actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0 = do
    let m = actualizarMundo dt m0

    case estadoM m of
        NivelCompletado
            | not (registradaM m) -> do
                let siguiente = nivelNum m + 1
                    j = jugadorM m
                    v = vidas j
                    p = puntuacion j

                resultado <- cargarFase siguiente v p

                case resultado of
                    Right mundoNuevo -> do
                        guardarPartida ficheroPartida
                            (Partida siguiente v p)
                        return mundoNuevo

                    Left (ErrorFichero _) -> do
                        putStrLn "¡Has completado todos los niveles!"
                        registrarFinal nombre m

                    Left err -> do
                        print err
                        registrarFinal nombre m

        GameOver
            | not (registradaM m) ->
                registrarFinal nombre m

        _ -> return m


-- Funcion auxiliar: registrarFinal
-- Registra la puntuacion una sola vez.

registrarFinal :: String -> Mundo -> IO Mundo
registrarFinal nombre m = do
    let puntosJugador = puntuacion (jugadorM m)

    _ <- registrarPuntuacion ficheroLeaderboard
             (Entrada nombre puntosJugador)

    return (m { registradaM = True })
