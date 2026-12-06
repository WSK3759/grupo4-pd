module Matriz
    ( Pos, Matriz
    , gridAMatriz, matrizAGrid
    , dimensiones, celdaEn
    , vecinos, posicionesDe
    , conteoPorFila
    , distancias, metaAlcanzable
    , posicionMundo
    ) where

import Data.Array
import qualified Data.Map as M
import qualified Cola as C

import Tipos (Celda(..), Grid, Vector2, esSolido, esMeta, anchoBaldosa, altoBaldosa, yBaseNivel)

------------------------------------------------
-- Bloque 2 - Matrices y estructuras de nivel (2.7 puntos)
------------------------------------------------

-- SUBTAREA 4 - La rejilla como Data.Array (1.2 puntos)

-- Posicion en la matriz: (fila, columna); la esquina superior izquierda es (0,0)
type Pos = (Int, Int)

-- Rejilla del nivel: una celda por cada posicion
type Matriz = Array Pos Celda


-- gridAMatriz
-- Convierte una lista de filas en una matriz con indices desde (0,0).
-- Las filas mas cortas que la mas larga se completan con Vacio.
gridAMatriz :: Grid -> Matriz
gridAMatriz g = listArray ((0, 0), (f - 1, c - 1)) (concatMap completa g)
    where
        f = length g
        c = maximum (0 : map length g)
        completa fila = take c (fila ++ repeat Vacio)

-- matrizAGrid
-- Operacion inversa de gridAMatriz: una lista de filas por cada fila de la matriz.
matrizAGrid :: Matriz -> Grid
matrizAGrid m = [[m ! (i, j) | j <- [0 .. c - 1]] | i <- [0 .. f - 1]]
    where
        (f, c) = dimensiones m

-- dimensiones
-- Numero de filas y de columnas de la matriz (T11, p. 21: el extremo
-- superior del rango da el tamano; aqui los indices empiezan en 0, luego se suma 1).
dimensiones :: Matriz -> (Int, Int)
dimensiones m = (f + 1, c + 1)
    where
        (f, c) = snd (bounds m)

-- celdaEn
-- Celda de una posicion, o Nothing si esta fuera de la matriz (T11, p. 16).
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p
    | inRange (bounds m) p = Just (m ! p)
    | otherwise            = Nothing

-- vecinos
-- Posiciones adyacentes (arriba, abajo, izquierda, derecha) que estan
-- dentro de la matriz y no son solidas.
vecinos :: Matriz -> Pos -> [Pos]
vecinos m (i, j) = [p | p <- [(i - 1, j), (i + 1, j), (i, j - 1), (i, j + 1)], libre p]
    where
        libre p = maybe False (not . esSolido) (celdaEn m p)

-- posicionesDe
-- Posiciones cuya celda cumple un predicado, en el orden de assocs (por filas).
posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe f m = [p | (p, c) <- assocs m, f c]

-- conteoPorFila
-- Numero de celdas solidas de cada fila (accumArray, T11, p. 11).
conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m = accumArray (+) 0 (0, f - 1) [(i, 1) | ((i, _), c) <- assocs m, esSolido c]
    where
        (f, _) = dimensiones m

-- distancias
-- Recorrido en anchura con una Cola desde el origen, moviendose por vecinos
-- no solidos. Devuelve el numero minimo de pasos hasta cada celda alcanzable
-- (el origen esta a 0). Si el origen esta fuera o es solido, el resultado es vacio.
-- Una celda se marca como visitada al encolarla, asi que no se recorre dos veces.
distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen = case celdaEn m origen of
    Just c | not (esSolido c) -> anchura (M.insert origen 0 M.empty) (C.inserta (origen, 0) C.vacia)
    _                         -> M.empty
    where
        -- La cola guarda cada posicion pendiente junto con su distancia.
        anchura dist cola
            | C.esVacia cola = dist
            | otherwise      = anchura dist' cola'
            where
                (p, d)  = C.primero cola
                nuevos  = [q | q <- vecinos m p, not (M.member q dist)]
                dist'   = foldl (\acc q -> M.insert q (d + 1) acc) dist nuevos
                cola'   = foldl (\c q -> C.inserta (q, d + 1) c) (C.resto cola) nuevos

-- metaAlcanzable
-- Comprueba si hay una celda meta entre las alcanzables desde el origen.
metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m origen = any (esMeta . (m !)) (M.keys (distancias m origen))


-- SUBTAREA 5 (parte en este modulo) - Del fichero de nivel a los objetos del mundo

-- posicionMundo
-- Esquina inferior izquierda de una celda en el mundo. La fila 0 es la mas
-- alta, asi que se invierte la fila; la fila inferior tiene su borde
-- inferior en yBaseNivel.
posicionMundo :: Matriz -> Pos -> Vector2
posicionMundo m (i, j) = (fromIntegral j * anchoBaldosa,
                          fromIntegral (f - 1 - i) * altoBaldosa + yBaseNivel)
    where
        (f, _) = dimensiones m