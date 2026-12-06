{-# LANGUAGE ViewPatterns #-}

module Clientes where

import qualified PilaTA as P
import Text.Read (readMaybe)

import qualified ColaDL as C

-- ---------------------------------------------------------------------
-- BLOQUE 1 - TIPOS ABSTRACTOS DE DATOS 
-- ---------------------------------------------------------------------
-- ---------------------------------------------------------------------
-- SUBTAREA 1 - CLIENTES DE PILA 
-- ---------------------------------------------------------------------

-- Función: cimaSegura 
-- Devuelve la cima de una pila como Just x, o Nothing si está vacía.


cimaSegura :: P.Pila a -> Maybe a
cimaSegura pila
    | P.esVacia pila = Nothing
    | otherwise      = Just (P.cima pila)

-- Función: elementos
-- Devuelve los elementos de una pila en una lista, de la cima al fondo.

elementos :: P.Pila a -> [a]
elementos pila
    | P.esVacia pila = []
    | otherwise = P.cima pila : elementos (P.desapila pila)

-- Función: vistaPila
-- Devuelve la cima y el resto de una pila, o Nothing si esta vacia.

vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila pila
    | P.esVacia pila = Nothing
    | otherwise = Just (P.cima pila, P.desapila pila)

-- Función: invierte
-- Invierte los elementos de una pila usando patrones de vista.

invierte :: P.Pila a -> P.Pila a
invierte pila = auxiliar pila P.vacia
    where
        auxiliar :: P.Pila a -> P.Pila a -> P.Pila a
        auxiliar (vistaPila -> Nothing) acumulada = acumulada
        auxiliar (vistaPila -> Just (x, resto)) acumulada =
            auxiliar resto (P.apila x acumulada)


-- Funcion: evaluaRPN
-- Evalua una expresion usando una pila.
-- Devuelve Nothing si la expresion es incorrecta.

evaluaRPN :: String -> Maybe Int
evaluaRPN cadena = evaluar (words cadena) P.vacia
    where
        evaluar [] pila
            | P.esVacia pila = Nothing
            | P.esVacia (P.desapila pila) = Just (P.cima pila)
            | otherwise = Nothing

        evaluar (x:xs) pila
            | x == "+" = operar (+) xs pila
            | x == "-" = operar (-) xs pila
            | x == "*" = operar (*) xs pila
            | otherwise = case readMaybe x of
                Just n  -> evaluar xs (P.apila n pila)
                Nothing -> Nothing

        operar f xs pila
            | P.esVacia pila = Nothing
            | P.esVacia resto1 = Nothing
            | otherwise = evaluar xs (P.apila (f segundo primero) resto2)
            where
                primero = P.cima pila
                resto1 = P.desapila pila
                segundo = P.cima resto1
                resto2 = P.desapila resto1


-- ---------------------------------------------------------------------
-- SUBTAREA 2 - CLIENTES DE COLA (0.5 puntos)
-- ---------------------------------------------------------------------

-- Funcion: vistaCola
-- Devuelve el primer elemento y el resto de la cola.
-- Si esta vacia, devuelve Nothing.

vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola cola
    | C.esVacia cola = Nothing
    | otherwise = Just (C.primero cola, C.resto cola)


-- Funcion: longitud
-- Cuenta cuantos elementos tiene una cola.

longitud :: C.Cola a -> Int
longitud cola
    | C.esVacia cola = 0
    | otherwise = 1 + longitud (C.resto cola)


-- Funcion: concatena
-- Une dos colas, manteniendo primero los elementos de la primera.

concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 c2
    | C.esVacia c2 = c1
    | otherwise = concatena (C.inserta (C.primero c2) c1) (C.resto c2)
