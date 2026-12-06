
module Dic
    ( Dic,
    vacio,
    esVacio,
    inserta,
    busca,
    borra,
    claves, aLista, deLista
    ) where

-- ---------------------------------------------------------------------
-- BLOQUE 1 - TIPOS ABSTRACTOS DE DATOS
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 3 - Dic: diccionarios con arboles de busqueda (1.2 puntos)
-- ---------------------------------------------------------------------

-- Representa un diccionario mediante un arbol binario de busqueda.

data Dic k v = H
             | N (Dic k v) k v (Dic k v)


-- Funcion: vacio
-- Crea un diccionario vacio

vacio :: Dic k v
vacio = H


-- Funcion: esVacio
-- Comprueba si un diccionario esta vacio

esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False


-- Funcion: inserta
-- Inserta una clave y su valor en el diccionario
-- Si la clave ya existe sustituye su valor

inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N izq clave valor der)
    | k < clave = N (inserta k v izq) clave valor der
    | k > clave = N izq clave valor (inserta k v der)
    | otherwise = N izq clave v der


-- Funcion: busca
-- Busca el valor asociado a una clave
-- Devuelve Nothing si no existe

busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N izq clave valor der)
    | k < clave = busca k izq
    | k > clave = busca k der
    | otherwise = Just valor

-- ---------------------------------------------------------------------
-- Funcion: borra
-- Elimina una clave del diccionario.
-- Si no existe, deja el diccionario igual.
-- ---------------------------------------------------------------------

borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H  -- Si el arbol esta vacio, no hay nada que borrar

borra k (N izq clave valor der)
    -- Si la clave es menor, buscamos en el subarbol izquierdo
    | k < clave = N (borra k izq) clave valor der

    -- Si la clave es mayor, buscamos en el subarbol derecho
    | k > clave = N izq clave valor (borra k der)

    -- Si encontramos la clave, eliminamos el nodo y unimos sus hijos
    | otherwise = une izq der


-- Funcion auxiliar: une
-- Une los dos subarboles cuando eliminamos un nodo.

une :: Dic k v -> Dic k v -> Dic k v
une H arbol = arbol  -- Si el izquierdo esta vacio, dejamos el derecho
une arbol H = arbol  -- Si el derecho esta vacio, dejamos el izquierdo

une izq der =
    case minimo der of
        -- Usamos el menor del subarbol derecho como nueva raiz
        Just (k,v) -> N izq k v (borraMin der)
        Nothing -> izq


-- Funcion auxiliar: minimo
-- Busca el elemento con la clave mas pequena.

minimo :: Dic k v -> Maybe (k,v)
minimo H = Nothing  -- Arbol vacio

minimo (N H k v _) = Just (k,v)  -- No hay nada mas a la izquierda

minimo (N izq _ _ _) = minimo izq  -- Seguimos buscando por la izquierda


-- Funcion auxiliar: borraMin
-- Elimina el elemento con la clave mas pequena.

borraMin :: Dic k v -> Dic k v
borraMin H = H  -- Arbol vacio

-- Si no hay hijo izquierdo, el derecho ocupa su lugar
borraMin (N H _ _ der) = der

-- Seguimos por la izquierda hasta encontrar el minimo
borraMin (N izq k v der) = N (borraMin izq) k v der



-- Funcion: claves
-- Devuelve las claves del diccionario en orden creciente.

claves :: Dic k v -> [k]
claves dic = [k | (k,_) <- aLista dic]

-- Funcion: aLista
-- Convierte el diccionario en una lista de pares (clave, valor).
-- Los elementos aparecen ordenados por su clave.

aLista :: Dic k v -> [(k,v)]
aLista H = []
aLista (N izq k v der) = aLista izq ++ [(k,v)] ++ aLista der

-- Funcion: deLista
-- Crea un diccionario a partir de una lista de pares.
-- Si una clave se repite, conserva el ultimo valor.

deLista :: Ord k => [(k,v)] -> Dic k v
deLista xs = foldl insertarPar vacio xs --queremos recorrer la lista de izquierda a derecha e ir construyendo el diccionario


-- Funcion auxiliar: insertarPar
-- Inserta un par (clave, valor) en un diccionario.

insertarPar :: Ord k => Dic k v -> (k,v) -> Dic k v
insertarPar dic (k,v) = inserta k v dic


-- ---------------------------------------------------------------------
-- Instancia Show
-- Permite mostrar el diccionario con las claves ordenadas.
-- ---------------------------------------------------------------------

instance (Show k, Show v) => Show (Dic k v) where
    show dic = "{" ++ mostrarPares (aLista dic) ++ "}"


-- Funcion auxiliar: mostrarPares
-- Convierte los pares en texto, separados por comas.

mostrarPares :: (Show k, Show v) => [(k,v)] -> String
mostrarPares [] = []
mostrarPares [(k,v)] = show k ++ ":" ++ show v
mostrarPares ((k,v):xs) =
    show k ++ ":" ++ show v ++ ", " ++ mostrarPares xs
