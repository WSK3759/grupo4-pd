module Dic (Dic,
            vacio,
            inserta,
            busca,
            borra,
            esVacio,
            claves,
            aLista,
            deLista
            ) where

import Data.List (intercalate)

-- BQ1 - SUBTAREA 3: Dic diccionarios con árboles de búsqueda

-- Tipo Abstracto `Dic` implementado como un árbol binario de búsqueda
data Dic k v = H | N (Dic k v) k v (Dic k v)
    deriving (Eq)

-- instancia de Show para mostrar el diccionario como `{1:"a", 2:"b", 3:"c"}`
instance (Show k, Show v) => Show (Dic k v) where
    show dic = "{" ++ intercalate ", " [show k ++ ":" ++ show v | (k, v) <- aLista dic] ++ "}"

-- 1. vacio -> Constructor del Diccionario vacío
vacio :: Dic k v
vacio = H

-- 2. esVacio -> Dado un Dic devuelve si es vacío (True) o no (False)
esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

-- 3. inserta -> Dada una clave (k), un valor y un Dic, 
-- devuelve el diccionario con la clave y el valor nuevos insertado
inserta :: Ord k => k -> v -> Dic k v -> Dic k v -- si la clave ya existe, sustituye el valor
inserta k v H = N H k v H
inserta k v (N i k' v' d)
    | k < k'    = N (inserta k v i) k' v' d
    | k > k'    = N i k' v' (inserta k v d)
    | otherwise = N i k v d

-- 4. busca -> Dada una clave `k` y un Dic , devuelve un Maybe v, siendo v el valor asociado a k, o Nothing si no existe la clave
busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N i k' v d)
    | k < k' = busca k i
    | k > k' = busca k d
    | otherwise = Just v 

-- 5. borra -> 
borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N i k' v' d)
    | k < k' = N (borra k i) k' v' d
    | k > k' = N i k' v' (borra k d)
    | otherwise = une i d

-- Auxiliar: une dos subarboles despues de eliminar la raiz
-- Si hay dos hijos, sustituye por el minimo del subarbol derecho
une :: Dic k v -> Dic k v -> Dic k v
une H d = d
une i H = i
une i d = N i kMin vMin (borraMin d)
    where (kMin, vMin) = minimo d

minimo :: Dic k v -> (k, v)
minimo (N H k v _) = (k, v)
minimo (N i _ _ _) = minimo i
minimo H           = error "Dic.minimo: diccionario vacio"

borraMin :: Dic k v -> Dic k v 
borraMin (N H _ _ d) = d
borraMin (N i k v d) = N (borraMin i) k v d
borraMin H           = H

-- 6. claves -> Dado un Dic devuelve su lista de claves
claves :: Dic k v -> [k]
claves H = []
claves (N i k v d) = claves i ++ [k] ++ claves d

-- 7. aLista -> Dado un Dic, devuelve una lista de pares con sus claves y valores
aLista :: Dic k v -> [(k,v)]
aLista H           = []
aLista (N i k v d) = aLista i ++ [(k,v)] ++ aLista d

-- 8. deLista -> Dada una lista de pares clave valor, devuelve el Dic resultante de los elementos de dicha lista
deLista :: Ord k => [(k,v)] -> Dic k v
deLista = foldl (\acc (k,v) -> inserta k v acc) vacio

