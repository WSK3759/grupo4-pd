{-# LANGUAGE ViewPatterns #-}

module Clientes
    ( cimaSegura, elementos, vistaPila, invierte, evaluaRPN
    ) where

import qualified Pila as P
import qualified Cola as C
import qualified Dic as D
import Text.Read (readMaybe)

-- Bloque 1 - Tipos abstractos de datos 
-- SUBTAREA 1 - Clientes de Pila 

-- cimaSegura
cimaSegura :: P.Pila a -> Maybe a
cimaSegura p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p)

-- elementos
elementos :: P.Pila a -> [a]
elementos p
    | P.esVacia p = []
    | otherwise   = P.cima p : elementos (P.desapila p)

-- vistaPila
vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p, P.desapila p)

-- invierte
invierte :: P.Pila a -> P.Pila a
invierte = aux P.vacia
    where
        aux acc (vistaPila -> Just (x, resto)) = aux (P.apila x acc) resto
        aux acc _  = acc

-- aplicarOperador
aplicarOperador :: String -> Maybe (Int -> Int -> Int)
aplicarOperador "+" = Just (+)
aplicarOperador "-" = Just (-)
aplicarOperador "*" = Just (*)
aplicarOperador _   = Nothing

-- evaluaRPN
evaluaRPN :: String -> Maybe Int
evaluaRPN = aux P.vacia . words
    where
        aux p [] = case vistaPila p of
            Just (x, resto) | P.esVacia resto -> Just x
            _  -> Nothing

        aux p (s:ss) = case aplicarOperador s of
            Just f -> do
                (b, p1) <- vistaPila p
                (a, p2) <- vistaPila p1
                aux (P.apila (f a b) p2) ss
            Nothing -> do
                n <- readMaybe s
                aux (P.apila n p) ss


-- SUBTAREA 2 - Clientes de Cola (0.5 puntos)

-- vistaCola
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
    | C.esVacia c = Nothing
    | otherwise   = Just (C.primero c, C.resto c)

-- longitud
longitud :: C.Cola a -> Int
longitud (vistaCola -> Just (_, resto)) = 1 + longitud resto
longitud _  = 0

-- concatena
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 (vistaCola -> Just (x, c2)) = concatena (C.inserta x c1) c2
concatena c1 _  = c1