
{-# OPTIONS_GHC -Wno-orphans #-}

module BonusFunctor () where

import qualified PilaTA as P
import qualified ColaDL as C
import qualified Dic as D

-- ---------------------------------------------------------------------
-- BONUS - FUNCTORES
-- ---------------------------------------------------------------------

-- Apartado a: Functor para Pila.
-- Aplica una funcion a todos los elementos de la pila.

instance Functor P.Pila where
    fmap f pila
        | P.esVacia pila = P.vacia
        | otherwise =
            P.apila (f (P.cima pila))
                    (fmap f (P.desapila pila))


-- Apartado a: Functor para Cola.
-- Aplica una funcion respetando el orden de la cola.

instance Functor C.Cola where
    fmap f cola = recorrer cola C.vacia
        where
            recorrer origen destino
                | C.esVacia origen = destino
                | otherwise =
                    recorrer (C.resto origen)
                            (C.inserta (f (C.primero origen)) destino)


-- Apartado b: Functor para Dic.
-- Transforma los valores sin modificar las claves.

instance Ord k => Functor (D.Dic k) where
    fmap f dic =
        D.deLista [(k, f v) | (k,v) <- D.aLista dic]
