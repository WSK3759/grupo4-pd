
module Matriz where

import Data.Array
import qualified Data.Map as M
import qualified ColaDL as C
import Tipos

-- ---------------------------------------------------------------------
-- BLOQUE 2 - MATRICES Y ESTRUCTURAS DE NIVEL (2.7 puntos)
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 4 - LA REJILLA COMO DATA.ARRAY (1.2 puntos)
-- ---------------------------------------------------------------------

-- Tipos para las posiciones y la matriz del nivel.

type Pos = (Int, Int)
type Matriz = Array Pos Celda

-- Funcion: gridAMatriz
-- Convierte una rejilla de listas en una matriz.
-- Las filas mas cortas se completan con celdas vacias.

gridAMatriz :: Grid -> Matriz
gridAMatriz filas =
    listArray ((0,0),(f-1,c-1)) (concatMap completar filas)
    where
        f = length filas
        c = maximum (0 : map length filas)

        completar fila = take c (fila ++ repeat Vacio)


-- Funcion: matrizAGrid
-- Convierte una matriz en una lista de filas.

matrizAGrid :: Matriz -> Grid
matrizAGrid m =
    [[m ! (i,j) | j <- [0..c-1]] | i <- [0..f-1]]
    where
        (f,c) = dimensiones m


-- Funcion: dimensiones
-- Devuelve el numero de filas y columnas de la matriz.

dimensiones :: Matriz -> (Int, Int)
dimensiones m = (f2-f1+1, c2-c1+1)
    where
        ((f1,c1),(f2,c2)) = bounds m


-- Funcion: celdaEn
-- Devuelve la celda de una posicion si esta dentro de la matriz.
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m p
    | inRange (bounds m) p = Just (m ! p)
    | otherwise = Nothing


-- Funcion: vecinos
-- Devuelve las posiciones vecinas que estan dentro de la matriz
-- y que no son celdas solidas.

vecinos :: Matriz -> Pos -> [Pos]
vecinos m (i,j) =
    [p | p <- posiciones, celdaEn m p /= Nothing,
         celdaEn m p /= Just Solido]
    where
        posiciones = [(i-1,j), (i+1,j), (i,j-1), (i,j+1)]



-- Funcion: posicionesDe
-- Devuelve las posiciones de las celdas que cumplen una condicion.

posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe condicion m =
    [pos | (pos,celda) <- assocs m, condicion celda]


-- Funcion: conteoPorFila
-- Cuenta cuantas celdas solidas hay en cada fila de la matriz.

conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m =
    accumArray (+) 0 (0,f-1) -- accumArray construye un array acumulando valores
        [(i,1) | ((i,_),celda) <- assocs m, esSolido celda]
    where
        (f,_) = dimensiones m


-- Funcion: distancias
-- Calcula la distancia minima desde una posicion hasta las
-- demas celdas alcanzables, utilizando una cola.

distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m origen
    | celdaEn m origen == Nothing = M.empty
    | celdaEn m origen == Just Solido = M.empty
    | otherwise = recorrer (C.inserta origen C.vacia) (M.singleton origen 0)
    where
        -- Recorre las posiciones pendientes de la cola.
        recorrer :: C.Cola Pos -> M.Map Pos Int -> M.Map Pos Int
        recorrer cola visitados
            | C.esVacia cola = visitados
            | otherwise = recorrer colaNueva visitadosNuevos
            where
                actual = C.primero cola
                restoCola = C.resto cola
                d = M.findWithDefault 0 actual visitados
                (colaNueva, visitadosNuevos) =
                    anadirVecinos (vecinos m actual) (d+1) restoCola visitados

        -- Anade los vecinos que todavia no hemos visitado.
        anadirVecinos :: [Pos] -> Int -> C.Cola Pos -> M.Map Pos Int
                      -> (C.Cola Pos, M.Map Pos Int)
        anadirVecinos [] _ cola visitados = (cola, visitados)
        anadirVecinos (p:ps) d cola visitados
            | M.member p visitados = anadirVecinos ps d cola visitados
            | otherwise = anadirVecinos ps d
                (C.inserta p cola) (M.insert p d visitados)


-- Funcion: metaAlcanzable
-- Comprueba si se puede llegar a una meta desde una posicion.

metaAlcanzable :: Matriz -> Pos -> Bool
metaAlcanzable m origen =
    or [celdaEn m p == Just META | p <- M.keys (distancias m origen)]


-- ---------------------------------------------------------------------
-- SUBTAREA 5 - DEL FICHERO DE NIVEL A LOS OBJETOS DEL MUNDO
-- ---------------------------------------------------------------------

-- Funcion: posicionMundo
-- Calcula la posicion de una celda dentro del mundo del juego.

posicionMundo :: Matriz -> Pos -> Vector2
posicionMundo m (i,j) =
    (fromIntegral j * anchoBaldosa,
     fromIntegral (f-1-i) * altoBaldosa + yBaseNivel)
    where
        (f,_) = dimensiones m
