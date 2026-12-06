{-# OPTIONS_GHC -Wno-orphans #-}

module Functores () where

import qualified PilaTA as P
import qualified ColaDL as C

-- Instancia de PilaTA con Functores: Transforma los elementos de una pila conservando su orden
instance Functor P.Pila where
    fmap f p
        | P.esVacia p = P.vacia
        | otherwise   = P.apila (f (P.cima p)) (fmap f (P.desapila p))

-- Instancia de ColaDL con Functores: Transforma los elementos de una cola conservando el orden FIFO
instance Functor C.Cola where
    fmap f c = mapCola f c C.vacia -- Func Auxiliar para 

-- Recorre la cola original y acumula los elementos transformados
mapCola :: (a -> b) -> C.Cola a -> C.Cola b -> C.Cola b
mapCola f origen fin
    | C.esVacia origen = fin
    | otherwise = mapCola f (C.resto origen) (C.inserta (f (C.primero origen)) fin)