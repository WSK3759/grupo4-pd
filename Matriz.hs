module Matriz (Pos,
               Matriz,
               gridAMatriz,
               matrizAGrid,
               dimensiones,
               celdaEn,
               vecinos,
               posicionesDe,
               conteoPorFila,
               distancias,
               metaAlcanzable,
               posicionMundo
            ) where

import Data.Array
import qualified Data.Map as M
import qualified ColaDL as C
import Tipos

-- BQ2 - SUBTAREA 4: La rejilla como Data.Array
-- tipos sinónimos predefinidos:
type Pos = (Int, Int) -- () (fila, columna); la esquina superior izquierda es (0,0)

type Matriz = Array Pos Celda

-- 1. gridAMatriz -> Dado un nivel (Grid), lo transforma en una Matriz 
-- Las filas cortas se completan con Vacio
gridAMatriz :: Grid -> Matriz
gridAMatriz g
    | null g || null (head g) = array ((0,0),(0,0)) []
    | otherwise               = listArray ((0,0), (f-1, c-1)) celdas
    where (f,c)  = (length g, maximum (map length g))
          celdas = [if col < length fila then fila !! col else Vacio | fila <- g, col <- [0.. c - 1]]

-- 2. matrizAGrid -> Dada una Matriz (array), devuelve su Grid
matrizAGrid :: Matriz -> Grid
matrizAGrid m = [ [m ! (f, c) | c <- [0..cols-1] ] | f <- [0..filas-1]]
    where 
        (filas, cols) = dimensiones m

-- 3. dimensiones -> Dada una Matriz devuelve sus dimensiones (Int, Int)
dimensiones :: Matriz -> (Int, Int)
dimensiones m = (fmax - fmin + 1, cmax - cmin + 1)
    where
        ((fmin, cmin), (fmax, cmax)) = bounds m

-- 4. celdaEn -> Dada una Matriz y una Pos, devuelve Just Celda que corresponde a esa posicion, 
-- o Nothing si está fuera de la Matriz
celdaEn :: Matriz -> Pos -> Maybe Celda
celdaEn m (f,c)
    | inRange (bounds m) (f,c) = Just (m ! (f,c))
    | otherwise                = Nothing

-- 5. vecinos -> Dada una Matriz y una Pos devuelve las posiciones vecinas en el orden
-- arriba, abajo, izquierda, derecha
vecinos :: Matriz -> Pos -> [Pos]
vecinos m (f,c) = [p | p <- [(f-1, c), (f+1, c), (f, c-1), (f, c+1)], inRange (bounds m) p]

-- 6. posicionesDe -> Dado un predicado y una Matriz, devuelve la lista de posiciones de las celdas que cumplen dicho predicado
posicionesDe :: (Celda -> Bool) -> Matriz -> [Pos]
posicionesDe p m = [(f,c) | ((f,c), celda) <- assocs m, p celda]


-- 7. conteoPorFila -> Dada una Matriz devuelve un Array donde cada celda c contiene el total de celdas
-- sólidas en la fila c. Debe implementarse con accumArray
conteoPorFila :: Matriz -> Array Int Int
conteoPorFila m = accumArray (+) 0 (0, f-1) [(c,1) | ((c,_), celda) <- assocs m, esSolido celda]
    where
        (f,_) = dimensiones m

-- 8. distancias -> Dada una Matriz y una Pos, calcula la distancia minima desde la posicion
-- dada a todas las celdas transitables (no sólidas) mediante un recorrido BFS con el TAD ColaDL
distancias :: Matriz -> Pos -> M.Map Pos Int
distancias m inicio
    | not (inRange (bounds m) inicio) || esSolido (m ! inicio) = M.empty 
    | otherwise = bfs (C.inserta (inicio, 0) C.vacia) (M.singleton inicio 0) 
    where 
        bfs c dists 
            | C.esVacia c = dists 
            | otherwise   = 
                let (currPos, d) = C.primero c 
                    restoCola    = C.resto c 
                    -- Vecinos transitables (no sólidos) y no visitados previamente 
                    vcs = [ v | v <- vecinos m currPos , not (esSolido (m ! v)) , not (M.member v dists) ] 
                    nuevasDists = foldl (\acc v -> M.insert v (d + 1) acc) dists vcs 
                    nuevaCola = foldl (\acc v -> C.inserta (v, d + 1) acc) restoCola vcs 
                in bfs nuevaCola nuevasDists

-- 9. metaAlcanzable -> Dada una Matriz y una Pos, indica si existe al menos una celda META dentro del mapa de distancias alcanzables
metaAlcanzable :: Matriz -> Pos -> Bool 
metaAlcanzable m inicio = any (\p -> esMeta (m ! p)) (M.keys dists)
    where
        dists = distancias m inicio

-- T4 - SUBTAREA 5: Del fichero de nivel a los objetos del mundo

-- posicionMundo -> Calcula la esquina inferior izquierda de una celda en las coordenadas del mundo
posicionMundo :: Matriz -> Pos -> Vector2D 
posicionMundo m (i, j) = (fromIntegral j * anchoBaldosa, fromIntegral (filas - 1 - i) * altoBaldosa + yBaseNivel)
    where (filas, _) = dimensiones m