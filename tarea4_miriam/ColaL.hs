-- ColaL.hs
-- El TAD de las colas mediante listas.
-- Departamento de Ciencias de la Computación e I.A.
-- Universidad de Sevilla
-- =====================================================================

module ColaL
  (Cola,
   vacia,     -- Cola a
   inserta,   -- a -> Cola a -> Cola a
   primero,   -- Cola a -> a
   resto,     -- Cola a -> Cola a
   esVacia    -- Cola a -> Bool
  ) where

data Cola a = C [a]
  deriving Eq

instance Show a => Show (Cola a) where
  show (C xs) = "<" ++ concatMap (\x -> show x ++ "<") xs

vacia :: Cola a
vacia = C []

inserta :: a -> Cola a -> Cola a
inserta x (C xs) = C (xs ++ [x])

primero :: Cola a -> a
primero (C [])    = error "primero: cola vacia"
primero (C (x:_)) = x

resto :: Cola a -> Cola a
resto (C [])     = error "resto: cola vacia"
resto (C (_:xs)) = C xs

esVacia :: Cola a -> Bool
esVacia (C xs) = null xs
