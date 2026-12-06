module Dic
    ( Dic
    , vacio, esVacio
    , inserta, busca, borra
    , claves, aLista, deLista
    ) where

import Data.List (intercalate)

-- Bloque 1 - Tipos abstractos de datos 
-- SUBTAREA 3 - Dic: diccionarios con arboles de busqueda

-- Arbol binario de busqueda. Invariante: las claves del hijo izquierdo
-- son menores que la raiz y las del derecho, mayores.
-- El constructor no se exporta: el cliente no puede romper el invariante.
data Dic k v = H | N (Dic k v) k v (Dic k v)


-- vacio
-- El diccionario sin claves.
vacio :: Dic k v
vacio = H

-- esVacio
-- Comprueba si un diccionario no tiene ninguna clave.
esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

-- inserta
-- Asocia un valor a una clave; si la clave ya estaba, sustituye el valor.
inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N i c w d)
    | k < c     = N (inserta k v i) c w d
    | k > c     = N i c w (inserta k v d)
    | otherwise = N i k v d

-- busca
-- Valor asociado a una clave, o Nothing si la clave no esta.
busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N i c v d)
    | k < c     = busca k i
    | k > c     = busca k d
    | otherwise = Just v

-- borra
-- Elimina una clave con su valor; si la clave no estaba, no hace nada.
borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N i c v d)
    | k < c     = N (borra k i) c v d
    | k > c     = N i c v (borra k d)
    | otherwise = une i d

-- une (auxiliar, no exportada)
-- Une dos arboles tales que todas las claves del primero son menores que las del segundo. 
-- Si ambos tienen nodos, la nueva raiz es el minimo del segundo.
une :: Dic k v -> Dic k v -> Dic k v
une H d = d
une i H = i
une i d = N i k v (borraMin d)
    where
        (k, v) = minimo d

-- minimo (auxiliar, no exportada)
-- Par (clave, valor) de menor clave. Parcial: error si el arbol es vacio.
minimo :: Dic k v -> (k, v)
minimo H = error "minimo: diccionario vacio"
minimo (N H c v _) = (c, v)
minimo (N i _ _ _) = minimo i

-- borraMin (auxiliar, no exportada)
-- Arbol sin su nodo de menor clave (el vacio si ya era vacio).
borraMin :: Dic k v -> Dic k v
borraMin H = H
borraMin (N H _ _ d) = d
borraMin (N i c v d) = N (borraMin i) c v d

-- claves
-- Lista de las claves en orden creciente.
claves :: Dic k v -> [k]
claves = map fst . aLista

-- aLista
-- Lista de pares (clave, valor) en orden creciente de clave
aLista :: Dic k v -> [(k, v)]
aLista H = []
aLista (N i c v d) = aLista i ++ ((c, v) : aLista d)

-- deLista
-- Diccionario a partir de una lista de pares; si una clave se repite,
-- prevalece la ultima (cada insercion sustituye a la anterior).
deLista :: Ord k => [(k, v)] -> Dic k v
deLista = foldl (\d (k, v) -> inserta k v d) vacio

-- Escritura de un diccionario: {1:"a", 2:"b", 3:"c"}
instance (Show k, Show v) => Show (Dic k v) where
    show d = "{" ++ intercalate ", " [show k ++ ":" ++ show v | (k, v) <- aLista d] ++ "}"