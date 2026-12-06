module Juego
    ( cargarFase, actualizarFrameIO, manejarEventoIO
    ) where

import Graphics.Gloss.Interface.IO.Game (Event(..), Key(..), KeyState(..))
import Ficheros (ficheroPartida, ficheroLeaderboard, rutaNivel,
                 cargarNivel, guardarPartida, registrarPuntuacion)
import Jugador (vidas, puntuacion)
import Mundo (Mundo(..), construirMundo, actualizarMundo, manejarEvento)
import Nivel (ErrorNivel(..))
import Partida (Partida(..), Entrada(..))
import Sprites (cargarSprites)
import Tipos (EstadoJuego(..))

------------------------------------------------
-- Bloque 4 - Entrada/salida, sprites y bucle de juego (3.4 puntos)
------------------------------------------------

-- SUBTAREA 10 - El juego: mundo, niveles encadenados y puntuacion (1.65 puntos)

-- cargarFase
-- Carga el nivel n y sus sprites y construye el mundo con las vidas y puntos
-- dados. Left si el nivel no se puede cargar.
cargarFase :: Int -> Int -> Int -> IO (Either ErrorNivel Mundo)
cargarFase n v p = do
    resultado <- cargarNivel (rutaNivel n)
    case resultado of
        Left err -> return (Left err)
        Right nd -> do
            sprites <- cargarSprites n nd
            return (Right (construirMundo n nd v p sprites))

-- registrar (auxiliar, no exportada)
-- Anota la puntuacion del jugador en la tabla y marca el mundo como
-- registrado, para que no se anote una vez por fotograma.
registrar :: String -> Mundo -> IO Mundo
registrar nombre m = do
    _ <- registrarPuntuacion ficheroLeaderboard (Entrada nombre (puntuacion (jugadorM m)))
    return m { registradaM = True }

-- siguienteNivel (auxiliar, no exportada)
-- Pasa al nivel siguiente con las vidas y puntos actuales y guarda la partida.
-- Si no existe el fichero del nivel siguiente, el juego termina; si falla
-- por otro motivo, se muestra el error. En ambos casos se anota la puntuacion.
siguienteNivel :: String -> Mundo -> IO Mundo
siguienteNivel nombre m = do
    resultado <- cargarFase sig (vidas j) (puntuacion j)
    case resultado of
        Right nuevo -> do
            guardarPartida ficheroPartida (Partida sig (vidas j) (puntuacion j))
            return nuevo
        Left (ErrorFichero _) -> do
            putStrLn "¡Has completado todos los niveles!"
            registrar nombre m
        Left err -> do
            putStrLn ("No se pudo cargar el nivel " ++ show sig ++ ": " ++ show err)
            registrar nombre m
    where
        sig = nivelNum m + 1
        j   = jugadorM m

-- actualizarFrameIO
-- Funcion de actualizacion para playIO: avanza un paso con actualizarMundo y,
-- segun el estado resultante, pasa de nivel (una sola vez) o anota la
-- puntuacion al terminar la partida (una sola vez).
actualizarFrameIO :: String -> Float -> Mundo -> IO Mundo
actualizarFrameIO nombre dt m0 =
    case estadoM m of
        NivelCompletado | not (registradaM m) -> siguienteNivel nombre m
        GameOver        | not (registradaM m) -> registrar nombre m
        _                                     -> return m
    where
        m = actualizarMundo dt m0


-- manejarEventoIO
-- Manejador de eventos para playIO: con GameOver, la tecla r empieza una
-- partida nueva desde el nivel 1 (3 vidas, 0 puntos). En los demas casos
-- se usa manejarEvento. Si no se puede cargar el nivel, el mundo no cambia.
manejarEventoIO :: Event -> Mundo -> IO Mundo
manejarEventoIO ev m = case ev of
    EventKey (Char c) Down _ _ | estadoM m == GameOver && c `elem` "rR" -> do
        resultado <- cargarFase 1 3 0
        return (either (const m) id resultado)
    _ -> return (manejarEvento ev m)