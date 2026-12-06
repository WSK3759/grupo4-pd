
module Ranking
    ( mejorPorJugador
    , ranking
    ) where

import qualified Data.Map as M
import Data.List (sortOn)
import Data.Ord (Down(..))
import Partida

mejorPorJugador :: [Entrada] -> M.Map String Int
mejorPorJugador = foldr insertar M.empty
    where
        insertar e m = M.insertWith max (nombreJugador e) (puntos e) m

ranking :: Int -> M.Map String Int -> [Entrada]
ranking n m =
    map convertir (take n (sortOn ordenar (M.toList m)))
    where
        ordenar (nombre, p) = (Down p, nombre)
        convertir (nombre, p) = Entrada nombre p
