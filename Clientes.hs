{-# LANGUAGE ViewPatterns #-}

module Clientes (cimaSegura,
                 elementos,
                 invierte,
                 evaluaRPN
                ) where

import qualified PilaTA as P
import qualified ColaDL as C
import Text.Read (readMaybe)

-- BQ1 - SUBTAREA 1: Clientes de Pila

-- 1. cimaSegura -> Versión total de cima que devuelve Nothing si la pila está vacía o Just cima p si no lo está
cimaSegura :: P.Pila a -> Maybe a
cimaSegura p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p)

-- 2. elementos -> Dada una pila devuelve la lista de sus elementos desde la cima hasta el fondo
elementos :: P.Pila a -> [a]
elementos p
    | P.esVacia p = []
    | otherwise   = P.cima p : elementos (P.desapila p)

-- 3. vistaPila -> Dada una pila devuelve Nothing si la pila esta vacia o Just (cima p, desapila p) en caso contrario
vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila p
    | P.esVacia p = Nothing
    | otherwise   = Just (P.cima p, P.desapila p)


-- 4. invierte -> Invierte el orden de los elementos de la pila utilizando patrones de vista
invierte :: P.Pila a -> P.Pila a
invierte = aux P.vacia
    where
        aux ac (vistaPila -> Just (c, r)) = aux (P.apila c ac) r
        aux ac _                          = ac

-- 5. evaluaRPN -> Dada una expresión RPN `String`, la evalúa con los operadores +, - y *;
-- devuelve Nothing si hay símbolos no válidos, faltan operandos o sobran 
evaluaRPN :: String -> Maybe Int
evaluaRPN s = aux P.vacia (words s)
    where
        aux :: P.Pila Int -> [String] -> Maybe Int
        aux p [] = case elementos p of
            [res] -> Just res
            _     -> Nothing
        aux p (e:es)
            | e == "+" = aplicaOperador (+) p es
            | e == "-" = aplicaOperador (-) p es
            | e == "*" = aplicaOperador (*) p es
            | Just n <- (readMaybe e :: Maybe Int) = aux (P.apila n p) es
            | otherwise = Nothing
            
        aplicaOperador op p ls = case vistaPila p of
            Just (x, r) -> case vistaPila r of
                Just (y, r') -> aux (P.apila (x `op` y) r') ls
                Nothing      -> Nothing
            Nothing     -> Nothing

-- BQ1 - SUBTAREA 2: Clientes de Cola

-- 1. vistaCola -> Dada una Cola devuelve Nothing si la Cola está vacía o Just (primero, resto) si no lo está
-- (análoga a `vistaPila`)
vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
    | C.esVacia c = Nothing
    | otherwise   = Just (C.primero c, C.resto c)

-- 2. longitud -> Dada una Cola devuelve su longitud (numero de elementos que la componen como `Int`)
longitud :: C.Cola a -> Int
longitud (vistaCola -> Just (_, r)) = 1 + longitud r
longitud _                          = 0

-- 3. concatena -> Dada dos colas devuelve una cola concatenando al final de la primera la segunda, conservando el orden de ambas
concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 (vistaCola -> Just (p, r)) = concatena (C.inserta p c1) r
concatena _ c2     = c2 

-- SUBTAREA 3 - Dic: diccionarios con árboles de búsqueda