module Objeto
    ( Objeto(..), Plataforma(..), Meta(..), Enemigo(..), LadoColision(..)
    , solapan, colisionaCon, colisionaConAlguno
    , ladoColision, vivo, enemigosVivos
    ) where

import qualified Data.Map as Map
import Data.Maybe (isNothing)

import Tipos


------------------------------------------------
-- Bloque 1 - Definicion de tipos (3.0 puntos)
------------------------------------------------

-- SUBTAREA 3 - Una clase de tipos para los objetos del juego

-- Define las operaciones comunes a todos los objetos del juego.
class Objeto a where
  posicion    :: a -> Vector2
  boundingBox :: a -> BoundingBox
  animar      :: Float -> a -> a
  animar _ = id                    -- método con implementación por defecto


-- SUBTAREA 2 - Registros: jugador, enemigos y estado del juego

-- Representa un enemigo con su identificador, posicion (centro), velocidad,
-- dimensiones del sprite, caja de impacto (hitOffset, en fracciones del sprite),
-- patron de movimiento con su estado (periodo, contador e indice),
-- el instante de su muerte (si ha muerto) y si se puede matar pisandolo.

data Enemigo = Enemigo
    { idEnemigo    :: String
    , posEnemigo   :: Vector2
    , velEnemigo   :: Vector2
    , dimEnemigo   :: Vector2
    , hitOffset    :: BoundingBox
    , patronMov    :: [Vector2]
    , periodoMov   :: Int
    , contador     :: Int
    , indicePatron :: Int
    , tiempoMuerte :: Maybe Float
    , puedeMorir   :: Bool
    } deriving (Eq, Show)

-- SUBTAREA 3 - Tipos de objetos del juego

-- Representa una plataforma mediante su caja de colision.
newtype Plataforma = Plataforma BoundingBox
    deriving (Eq, Show)

-- Representa una meta mediante su posicion.
newtype Meta = Meta
    { posMeta :: Vector2 }
    deriving (Eq, Show)


-- SUBTAREA 3 - Instancias de la clase Objeto

-- Una plataforma tiene como posicion el origen de su caja.
instance Objeto Plataforma where
    posicion (Plataforma (x,y,_,_)) = (x,y)
    boundingBox (Plataforma caja) = caja

-- La meta tiene una caja de tamaño 70x80 (media baldosa de ancho y dos de alto):
-- Meta en (x, y) = (x, y, anchoBaldosa / 2, 2 * altoBaldosa)
instance Objeto Meta where
    posicion = posMeta
    boundingBox m = (x, y, anchoBaldosa / 2, 2 * altoBaldosa)
        where
            (x, y) = posMeta m

-- La caja del enemigo es la parte del sprite que marca su hitOffset,
-- calculada respecto a su posicion (el centro del sprite).
-- Al animarlo (una vez por fotograma) avanza segun su patron de movimiento:
-- tras periodoMov fotogramas pasa, cíclicamente, a la siguiente velocidad.
-- Si el patron es vacio, el enemigo no se mueve.
instance Objeto Enemigo where
    posicion = posEnemigo

    boundingBox e = (x - w/2 + w*ox, y - h/2 + h*oy, w*ow, h*oh)
        where
            (x, y)           = posEnemigo e
            (w, h)           = dimEnemigo e
            (ox, oy, ow, oh) = hitOffset e

    animar dt e
        | null (patronMov e)         = e
        | contador e >= periodoMov e = e { indicePatron = siguiente
                                         , velEnemigo   = velNueva
                                         , posEnemigo   = avanza velNueva
                                         , contador     = 0 }
        | otherwise                  = e { posEnemigo = avanza (velEnemigo e)
                                         , contador   = contador e + 1 }
        where
            siguiente = (indicePatron e + 1) `mod` length (patronMov e)
            velNueva  = patronMov e !! siguiente
            avanza v  = sumaVectores (posEnemigo e) (escalarVector dt v)


-- SUBTAREA 3 - Funciones de colision

-- solapan
-- Comprueba si dos cajas se solapan en ambos ejes.
-- Reutilizamos el razonamiento de la Tarea 1
solapan :: BoundingBox -> BoundingBox -> Bool
solapan (x1,y1,a1,h1) (x2,y2,a2,h2) =
    x1 + a1 > x2 &&
    x2 + a2 > x1 &&
    y1 + h1 > y2 &&
    y2 + h2 > y1

-- colisionaCon
-- Comprueba si dos objetos tienen sus cajas solapadas.
colisionaCon :: (Objeto a, Objeto b) => a -> b -> Bool
colisionaCon obj1 obj2 = solapan (boundingBox obj1) (boundingBox obj2)

-- colisionaConAlguno
-- Comprueba si un objeto colisiona con alguno de una lista.
colisionaConAlguno :: (Objeto a, Objeto b) => a -> [b] -> Bool
colisionaConAlguno obj xs = any (colisionaCon obj) xs


-- SUBTAREA 7 - Enemigos (0.75 puntos)

-- Lados de una caja (la segunda de ladoColision) por los que puede chocar la primera.
data LadoColision = Arriba | Abajo | Izquierda | Derecha
    deriving (Eq, Show)

-- ladoColision
-- Lado de la segunda caja por el que choca la primera: se calculan los cuatro
-- solapes y se elige el menor (en caso de empate, por este orden:
-- Abajo, Arriba, Izquierda, Derecha). Por ejemplo, A cae sobre B => Arriba.
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xa, ya, wa, ha) (xb, yb, wb, hb)
    | solapeAbajo     == menor = Abajo
    | solapeArriba    == menor = Arriba
    | solapeIzquierda == menor = Izquierda
    | otherwise                = Derecha
    where
        solapeIzquierda = (xa + wa) - xb
        solapeDerecha   = (xb + wb) - xa
        solapeArriba    = (yb + hb) - ya
        solapeAbajo     = (ya + ha) - yb
        menor           = minimum [solapeAbajo, solapeArriba, solapeIzquierda, solapeDerecha]

-- vivo
-- Un enemigo esta vivo si no puede morir o si todavia no tiene tiempo de muerte.
vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || isNothing (tiempoMuerte e)

-- enemigosVivos
-- Se queda solo con los enemigos que estan vivos.
enemigosVivos :: Map.Map Int Enemigo -> Map.Map Int Enemigo
enemigosVivos = Map.filter vivo