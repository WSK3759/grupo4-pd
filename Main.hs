
module Main (main) where

import Data.Char (isSpace)
import Graphics.Gloss (Display(..), white)
import Graphics.Gloss.Interface.IO.Game (playIO)

import Dibujo (dibujarMundo)
import Mundo (manejarEvento)
import Juego (cargarFase, actualizarFrameIO)

import Ficheros
    ( cargarPartida, leerLeaderboard, resumenNivel
    , rutaNivel, ficheroPartida, ficheroLeaderboard
    )

import Partida (Partida(..), Entrada(..))

import System.IO (hFlush, stdout)

import Ranking (ranking, mejorPorJugador)
-- ---------------------------------------------------------------------
-- PIEZAS SIN PUNTUACION (NECESARIAS PARA QUE EL JUEGO FUNCIONE)
-- ---------------------------------------------------------------------

-- Menu y programa principal


-- Ventana del juego.

ventana :: Display
ventana = InWindow "Aventuras en Jerez" (1000,600) (100,100)


-- Funcion: main
-- Inicia el menu principal.

main :: IO ()
main = menu


-- Funcion: menu
-- Muestra las opciones y ejecuta la seleccionada.

menu :: IO ()
menu = do
    putStrLn "\n--- AVENTURAS EN JEREZ ---"
    putStrLn "1. Nueva partida"
    putStrLn "2. Continuar partida guardada"
    putStrLn "3. Ver ranking"
    putStrLn "4. Resumen del nivel 1"
    putStrLn "5. Salir"
    putStr "Elige una opcion: "
    hFlush stdout
    opcion <- getLine

    case opcion of
        "1" -> do
            nombre <- pedirNombre
            iniciarPartida nombre 1 3 0
            menu

        "2" -> do
            partida <- cargarPartida ficheroPartida
            case partida of
                Nothing ->
                    putStrLn "No hay una partida guardada valida."

                Just p -> do
                    nombre <- pedirNombre
                    iniciarPartida nombre
                        (nivelGuardado p)
                        (vidasGuardadas p)
                        (puntuacionGuardada p)
            menu

        "3" -> do
            mostrarRanking
            menu

        "4" -> do
            resumenNivel (rutaNivel 1)
            menu

        "5" ->
            putStrLn "Hasta pronto."

        _ -> do
            putStrLn "Opcion incorrecta."
            menu


-- Funcion: pedirNombre
-- Pide un nombre no vacio y sin punto y coma.

pedirNombre :: IO String
pedirNombre = do
    putStr "Nombre del jugador: "
    hFlush stdout
    nombre <- getLine

    if any (not . isSpace) nombre && ';' `notElem` nombre
        then return nombre
        else do
            putStrLn "El nombre no puede estar vacio ni contener ';'."
            pedirNombre


-- Funcion: iniciarPartida
-- Carga el nivel y abre la ventana del juego.

iniciarPartida :: String -> Int -> Int -> Int -> IO ()
iniciarPartida nombre n v p = do
    resultado <- cargarFase n v p

    case resultado of
        Left err ->
            putStrLn ("Error al cargar el nivel: " ++ show err)

        Right mundo ->
            playIO ventana white 60 mundo
                (return . dibujarMundo)
                (\evento m -> return (manejarEvento evento m))
                (actualizarFrameIO nombre)


-- Funcion: mostrarRanking
-- Muestra las puntuaciones de los jugadores.


mostrarRanking :: IO ()
mostrarRanking = do
    entradas <- leerLeaderboard ficheroLeaderboard

    let tabla = ranking 10 (mejorPorJugador entradas)

    putStrLn "----- RANKING -----"

    if null tabla
        then putStrLn "Todavia no hay puntuaciones."
        else mapM_ mostrarEntrada (zip [1..] tabla)

-- Funcion auxiliar: mostrarEntrada
-- Escribe una entrada del ranking.

mostrarEntrada :: (Int, Entrada) -> IO ()
mostrarEntrada (n, e) =
    putStrLn (show n ++ ". " ++ nombreJugador e
              ++ " - " ++ show (puntos e) ++ " puntos")
