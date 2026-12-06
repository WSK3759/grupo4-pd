{-# LANGUAGE ViewPatterns #-}
module Clientes where

import qualified PilaTA as P
import qualified ColaDL as C
import qualified Dic as D

cimaSegura :: P.Pila a -> Maybe a
cimaSegura p
  | P.esVacia p = Nothing
  | otherwise   = Just (P.cima p)

elementos :: P.Pila a -> [a]
elementos p
  | P.esVacia p = []
  | otherwise   = P.cima p : elementos (P.desapila p)

vistaPila :: P.Pila a -> Maybe (a, P.Pila a)
vistaPila p
  | P.esVacia p = Nothing
  | otherwise   = Just (P.cima p, P.desapila p)

invierte :: P.Pila a -> P.Pila a
invierte p = aux p P.vacia
  where
    aux (vistaPila -> Nothing) acc = acc
    aux (vistaPila -> Just (x, resto)) acc = aux resto (P.apila x acc)
 
evaluaRPN :: String -> Maybe Int
evaluaRPN expresion = aux (words expresion) P.vacia
  where
    aux [] p
      | P.esVacia p = Nothing
      | P.esVacia (P.desapila p) = Just (P.cima p)
      | otherwise = Nothing

    aux (x:xs) p
      | x == "+" = calcula (+) xs p
      | x == "-" = calcula (-) xs p
      | x == "*" = calcula (*) xs p
      | otherwise = case reads x of
          [(n, "")] -> aux xs (P.apila n p)
          _         -> Nothing

    calcula f xs p
      | P.esVacia p || P.esVacia (P.desapila p) = Nothing
      | otherwise =
          let b = P.cima p
              a = P.cima (P.desapila p)
              resto = P.desapila (P.desapila p)
          in aux xs (P.apila (f a b) resto)

vistaCola :: C.Cola a -> Maybe (a, C.Cola a)
vistaCola c
  | C.esVacia c = Nothing
  | otherwise   = Just (C.primero c, C.resto c)

longitud :: C.Cola a -> Int
longitud c
  | C.esVacia c = 0
  | otherwise   = 1 + longitud (C.resto c)

concatena :: C.Cola a -> C.Cola a -> C.Cola a
concatena c1 c2
  | C.esVacia c1 = c2
  | otherwise   = C.inserta (C.primero c1) (concatena (C.resto c1) c2)