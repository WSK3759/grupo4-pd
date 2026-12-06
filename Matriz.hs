module Matriz where

import Data.Array
import Data.List (maximumBy)
import Data.Ord (comparing)
import qualified Data.Map as M
import qualified ColaDL as C
import Tipos

type Pos = (Int, Int)
type Matriz = Array Pos Celda

gridAMatriz :: Grid -> Matriz
gridAMatriz grid =
    let f = length grid
        c = maximum (0 : map length grid)
        completar fila = take c (fila ++ replicate c Vacio)
        celdas = concatMap completar grid
    in listArray ((0, 0), (f - 1, c - 1)) celdas

matrizAGrid :: Matriz -> Grid
matrizAGrid m =
    let ((f1, c1), (f2, c2)) = bounds m
    in [[m ! (i, j) | j <- [c1..c2]] | i <- [f1..f2]]

dimensiones :: Matriz -> (Int, Int)
dimensiones m =
    let ((f1, c1), (f2, c2)) = bounds m
    in (f2 - f1 + 1, c2 - c1 + 1)

celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p
    | inRange (bounds m) p = Just (m ! p)
    | otherwise            = Nothing

vecinos :: Matriz -> Pos -> [Pos]          -- arriba, abajo, izquierda, derecha
vecinos m (i,j) =
    [p | p <- [(i-1,j), (i+1,j), (i,j-1), (i,j+1)],
         celdaEn m p /= Nothing,
         celdaEn m p /= Just Solido]

posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe p m =
    [pos | (pos, celda) <- assocs m, p celda]

conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m =
    let ((f1,c1),(f2,c2)) = bounds m
        filas = [f1..f2]
        posiciones = assocs m
        solidos = [(i,1) | ((i,_), celda) <- posiciones, celda == Solido]
    in accumArray (+) 0 (f1,f2) solidos

distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen
    | celdaEn m origen == Nothing = M.empty
    | celdaEn m origen == Just Solido = M.empty
    | otherwise = aux (C.inserta origen C.vacia) (M.singleton origen 0)
  where
    aux cola mapa
        | C.esVacia cola = mapa
        | otherwise =
            let p = C.primero cola
                cola1 = C.resto cola
                d = mapa M.! p
                nuevos = [pos | pos <- vecinos m p, not (M.member pos mapa)]
                cola2 = foldl (flip C.inserta) cola1 nuevos
                mapa1 = foldl (\acum pos -> M.insert pos (d+1) acum) mapa nuevos
            in aux cola2 mapa1

metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m origen =
    any esMeta (M.keys (distancias m origen))
  where
    esMeta pos = celdaEn m pos == Just META

posicionMundo :: Matriz -> Pos -> Vector2D
posicionMundo m (i,j) =
    let (filas, _) = dimensiones m
    in ( fromIntegral j * anchoBaldosa
       , fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel
       )