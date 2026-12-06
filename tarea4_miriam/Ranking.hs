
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
mejorPorJugador entradas = foldl agregar M.empty entradas
    where
        agregar m e =
            M.insertWith max (nombreJugador e) (puntos e) m


-- Funcion: ranking
-- Devuelve las n mejores puntuaciones.
-- Ordena por puntos y, en caso de empate, por nombre.

ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m =
    take n (sortOn (\e -> (Down (puntos e), nombreJugador e)) entradas)
    where
        entradas = [Entrada nombre pts | (nombre,pts) <- M.toList m]
