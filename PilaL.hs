-- PilaL.hs
-- El TAD de las pilas mediante listas (misma interfaz que PilaTA).
-- Departamento de Ciencias de la Computación e I.A.
-- Universidad de Sevilla
-- =====================================================================

module PilaL
  (Pila,
   vacia,      -- Pila a
   apila,      -- a -> Pila a -> Pila a
   cima,       -- Pila a -> a
   desapila,   -- Pila a -> Pila a
   esVacia     -- Pila a -> Bool
  ) where

data Pila a = P [a]
  deriving Eq

instance Show a => Show (Pila a) where
  show (P [])     = "-"
  show (P (x:xs)) = show x ++ "|" ++ show (P xs)

vacia :: Pila a
vacia = P []

apila :: a -> Pila a -> Pila a
apila x (P xs) = P (x:xs)

cima :: Pila a -> a
cima (P [])    = error "cima: pila vacia"
cima (P (x:_)) = x

desapila :: Pila a -> Pila a
desapila (P [])     = error "desapila: pila vacia"
desapila (P (_:xs)) = P xs

esVacia :: Pila a -> Bool
esVacia (P xs) = null xs
