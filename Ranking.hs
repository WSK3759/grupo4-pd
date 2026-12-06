module Ranking
    ( mejorPorJugador, ranking
    ) where

import Data.List (sortBy)
import Data.Ord (comparing, Down(..))
import qualified Data.Map as M

import Partida (Entrada(..))

------------------------------------------------
-- Bloque 4 - Entrada/salida, sprites y bucle de juego (3.4 puntos)
------------------------------------------------

-- SUBTAREA 8 (parte pura) - Ranking de puntuaciones

-- mejorPorJugador
-- La mejor puntuacion (el maximo) de cada jugador.
mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldl (\m e -> M.insertWith max (nombreJugador e) (puntos e) m) M.empty

-- ranking
-- Las n primeras entradas ordenadas por mas puntos y, a igualdad de
-- puntos, por nombre.
ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m = take n (sortBy (comparing clave) [Entrada nom p | (nom, p) <- M.toList m])
    where
        clave e = (Down (puntos e), nombreJugador e)
