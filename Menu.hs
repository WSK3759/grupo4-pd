module Menu (menu) where

import Graphics.Gloss (Display(..), white)
import Graphics.Gloss.Interface.IO.Game (playIO)

import Mundo
import Juego
import Render
import Ficheros
import Partida
import Ranking

-- TAREA 4 - BQ4 - SUBTAREA 10

-- Configuración de la ventana del juego
ventana :: Display
ventana = InWindow "Plataformas" (1000,600) (100,100)

-- jugar -> Inicia la ventana gráfica con el mundo indicado
jugar :: String -> Mundo -> IO ()
jugar nombre m = playIO ventana white 60 m (return . dibujarMundo) (\evento mundo -> return (manejarEvento evento mundo)) (actualizarFrameIO nombre)

-- pedirNombre -> Solicita un nombre válido para el jugador
pedirNombre :: IO String
pedirNombre = do
    putStrLn "Introduce tu nombre:"
    nombre <- getLine

    if all (`elem` " \t\r") nombre || ';' `elem` nombre
        then do
            putStrLn "Nombre no válido."
            pedirNombre
        else return nombre

-- iniciarPartida -> Carga el nivel indicado e inicia una partida
iniciarPartida :: String -> Int -> Int -> Int -> IO ()
iniciarPartida nombre n v p = do
    resultado <- cargarFase n v p

    case resultado of
        Left err -> putStrLn ("Error: " ++ show err)
        Right m -> jugar nombre m

-- nuevaPartida -> Inicia una partida desde el primer nivel
nuevaPartida :: IO ()
nuevaPartida = do
    nombre <- pedirNombre
    iniciarPartida nombre 1 3 0

-- continuarPartida -> Recupera una partida guardada y continúa el juego
continuarPartida :: IO ()
continuarPartida = do
    resultado <- cargarPartida ficheroPartida

    case resultado of
        Nothing -> putStrLn "No hay ninguna partida guardada válida."
        Just p -> do
            nombre <- pedirNombre
            iniciarPartida nombre
                (nivelGuardado p)
                (vidasGuardadas p)
                (puntuacionGuardada p)

-- mostrarRanking -> Muestra las diez mejores puntuaciones
mostrarRanking :: IO ()
mostrarRanking = do
    entradas <- leerLeaderboard ficheroLeaderboard

    let tabla = ranking 10 (mejorPorJugador entradas)

    putStrLn "----- RANKING -----"

    if null tabla
        then putStrLn "Todavía no hay puntuaciones."
        else mapM_ mostrarEntrada (zip [1..] tabla)
    where
        -- Imprime una entrada numerada del ranking.
        mostrarEntrada :: (Int, Entrada) -> IO ()
        mostrarEntrada (n,e) = putStrLn (show n ++ ". " ++ nombreJugador e ++ " - " ++ show (puntos e))

-- menu -> Función principal que muestra el menú principal y procesa la opción seleccionada
menu :: IO ()
menu = do
    putStrLn ""
    putStrLn "===== JUEGO DE PLATAFORMAS ====="
    putStrLn "1. Nueva partida"
    putStrLn "2. Continuar partida"
    putStrLn "3. Ver ranking"
    putStrLn "4. Resumen del nivel 1"
    putStrLn "5. Salir"
    putStrLn "Selecciona una opción:"

    opcion <- getLine
    case opcion of
        "1" -> nuevaPartida >> menu

        "2" -> continuarPartida >> menu

        "3" -> mostrarRanking >> menu

        "4" -> resumenNivel (rutaNivel 1) >> menu

        "5" -> putStrLn "Fin del programa."
        
        _ -> do
            putStrLn "Opción no válida."
            menu