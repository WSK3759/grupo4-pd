module Ranking ( 
    mejorPorJugador
    , ranking
) where

import Partida
import qualified Data.Map as M
import Data.List (sortOn)
import Data.Ord (Down(..))

-- TAREA 4 - BQ4 - SUBTAREA 8
-- 8. mejorPorJugador -> Obtiene la mayor puntuación registrada de cada jugador en un diccionario
mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldl insertar M.empty
    where
        -- Inserta una entrada conservando la puntuación máxima
        insertar :: M.Map String Int -> Entrada -> M.Map String Int
        insertar m e = M.insertWith max (nombreJugador e) (puntos e) m

-- 9. ranking -> Dado un Int n y un diccionario con las mejores puntuaciones de cada jugador, 
-- devuelve una lista con las N mejores puntuaciones siguiendo: orden por más puntos, y a igualdad de
-- puntos, por nombre
ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m = take n (sortOn criterio entradas)
    where
        entradas = [Entrada nombre p | (nombre,p) <- M.toList m]
        -- Establece el criterio de ordenación de las entradas.
        criterio :: Entrada -> (Down Int, String)
        criterio e = (Down (puntos e), nombreJugador e)