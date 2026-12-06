module Dic
  (Dic, vacio, inserta, busca, borra, esVacio,
   claves, aLista, deLista) where

import Data.List (intercalate)


data Dic k v = H
             | N (Dic k v) k v (Dic k v)

vacio :: Dic k v
vacio = H

inserta :: Ord k => k -> v -> Dic k v -> Dic k v
inserta k v H = N H k v H
inserta k v (N izq clave valor der)
  | k < clave = N (inserta k v izq) clave valor der
  | k > clave = N izq clave valor (inserta k v der)
  | otherwise = N izq k v der

busca :: Ord k => k -> Dic k v -> Maybe v
busca _ H = Nothing
busca k (N izq clave valor der)
  | k < clave = busca k izq
  | k > clave = busca k der
  | otherwise = Just valor

borra :: Ord k => k -> Dic k v -> Dic k v
borra _ H = H
borra k (N izq clave valor der)
  | k < clave = N (borra k izq) clave valor der
  | k > clave = N izq clave valor (borra k der)
  | otherwise = une izq der

une :: Dic k v -> Dic k v -> Dic k v
une H der = der
une izq H = izq
une izq der =
  let (k, v) = minimo der
  in N izq k v (borraMin der)

minimo :: Dic k v -> (k, v)
minimo (N H k v _) = (k, v)
minimo (N izq _ _ _) = minimo izq

borraMin :: Dic k v -> Dic k v
borraMin (N H _ _ der) = der
borraMin (N izq k v der) = N (borraMin izq) k v der

esVacio :: Dic k v -> Bool
esVacio H = True
esVacio _ = False

claves :: Dic k v -> [k]
claves H = []
claves (N izq k _ der) = claves izq ++ [k] ++ claves der

aLista :: Dic k v -> [(k, v)]
aLista H = []
aLista (N izq k v der) = aLista izq ++ [(k, v)] ++ aLista der

deLista :: Ord k => [(k, v)] -> Dic k v
deLista = foldl (\dic (k, v) -> inserta k v dic) vacio

instance (Show k, Show v) => Show (Dic k v) where
    show d = "{" ++ intercalate ", " (map mostrar (aLista d)) ++ "}"
      where
        mostrar (k, v) = show k ++ ":" ++ show v