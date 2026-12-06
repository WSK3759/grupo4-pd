
module Ranking
    ( mejorPorJugador, ranking
    ) where

import qualified Data.Map as M
import Data.List (sortOn)
import Data.Ord (Down(..))
import Partida (Entrada(..))

-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO (3.4 puntos)
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 8 - FICHEROS, PARTIDAS Y PUNTUACIONES (1.0 puntos)
-- ---------------------------------------------------------------------

-- Funcion: mejorPorJugador
-- Guarda la mejor puntuacion de cada jugador.

mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldr insertar M.empty
    where
        insertar e m =
            M.insertWith max (nombreJugador e) (puntos e) m

-- Funcion: ranking
-- Devuelve las n mejores puntuaciones.
-- Ordena por puntos y, en caso de empate, por nombre.

ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m = take n (sortOn criterio entradas)
    where
        entradas = [Entrada nombre p | (nombre,p) <- M.toList m]

        criterio :: Entrada -> (Down Int, String)
        criterio e = (Down (puntos e), nombreJugador e)
