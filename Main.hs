module Main (main) where

import System.IO (hFlush, stdout)
import Graphics.Gloss (Display(..), white)
import Graphics.Gloss.Interface.IO.Game (playIO)

import Ficheros (ficheroPartida, ficheroLeaderboard, rutaNivel,
                 cargarPartida, leerLeaderboard, resumenNivel)
import Partida (Partida(..), Entrada(..))
import Render (dibujarMundo)

-- Importacion justificada: hFlush y stdout vacian el buffer de salida para que
-- el mensaje del menu se vea antes de esperar la respuesta (T12, p. 13).
import System.IO (hFlush, stdout)
import Juego (cargarFase, actualizarFrameIO, manejarEventoIO)
------------------------------------------------
-- Bloque 4 - Menu de consola y bucle principal con playIO
------------------------------------------------

-- Configuracion de la ventana de juego.
ventana :: Display
ventana = InWindow "Plataformas - Tarea 4" (800, 600) (100, 100)

-- pedirLinea (auxiliar, no exportada)
-- Muestra un mensaje y lee una linea de la entrada estandar.
pedirLinea :: String -> IO String
pedirLinea prompt = do
    putStr prompt
    hFlush stdout
    getLine

-- pedirNombre (auxiliar, no exportada)
-- Pide un nombre de jugador valido (no vacio y sin el caracter ';').
pedirNombre :: IO String
pedirNombre = do
    nombre <- pedirLinea "Introduce tu nombre (sin ';' y no vacio): "
    if null nombre || ';' `elem` nombre
        then do
            putStrLn "Nombre no valido. Intentalo de nuevo."
            pedirNombre
        else return nombre

-- lanzarJuego (auxiliar, no exportada)
-- Carga el nivel indicado y abre la ventana de juego con playIO a 60 fps.
lanzarJuego :: String -> Int -> Int -> Int -> IO ()
lanzarJuego nombre niv v p = do
    res <- cargarFase niv v p
    case res of
        Left err    -> putStrLn ("Error al cargar el nivel: " ++ show err)
        Right mundo -> playIO ventana white 60 mundo
                        (return . dibujarMundo)
                        manejarEventoIO
                        (actualizarFrameIO nombre)

-- mostrarRanking (auxiliar, no exportada)
-- Imprime por consola la tabla de puntuaciones guardada.
mostrarRanking :: IO ()
mostrarRanking = do
    tabla <- leerLeaderboard ficheroLeaderboard
    putStrLn "\n--- RANKING ---"
    if null tabla
        then putStrLn "No hay puntuaciones registradas."
        else mapM_ (\(i, e) -> putStrLn (show i ++ ". " ++ nombreJugador e ++ " - " ++ show (puntos e)))
                   (zip [1 :: Int ..] tabla)

-- menu (auxiliar, no exportada)
-- Bucle principal del menu de consola.
menu :: IO ()
menu = do
    putStrLn "\n=== MENU PRINCIPAL ==="
    putStrLn "1. Nueva partida"
    putStrLn "2. Continuar partida guardada"
    putStrLn "3. Ver ranking"
    putStrLn "4. Resumen del nivel 1"
    putStrLn "5. Salir"
    opcion <- pedirLinea "Elige una opcion: "
    case opcion of
        "1" -> do
            nombre <- pedirNombre
            lanzarJuego nombre 1 3 0
            menu
        "2" -> do
            mp <- cargarPartida ficheroPartida
            case mp of
                Nothing -> putStrLn "No hay ninguna partida guardada valida."
                Just p  -> do
                    nombre <- pedirNombre
                    lanzarJuego nombre (nivelGuardado p) (vidasGuardadas p) (puntuacionGuardada p)
            menu
        "3" -> do
            mostrarRanking
            menu
        "4" -> do
            putStrLn ""
            resumenNivel (rutaNivel 1)
            menu
        "5" -> putStrLn "Hasta pronto!"
        _   -> do
            putStrLn "Opcion no reconocida."
            menu

-- main
-- Punto de entrada del programa: inicia el menu de consola.
main :: IO ()
main = menu