
module Objeto
    ( Objeto(..)
    , Plataforma(..)
    , Meta(..)
    , Enemigo(..)
    , LadoColision(..)
    , solapan
    , colisionaCon
    , colisionaConAlguno
    , ladoColision
    ) where

import Tipos
import Data.List (minimumBy)
import Data.Ord (comparing)
import qualified Data.Map as Map

-- Enemigo
data Enemigo = Enemigo
    { idEnemigo :: String
    , posEnemigo :: Vector2D
    , velEnemigo :: Vector2D
    , dimEnemigo :: Vector2D
    , hitOffset :: BoundingBox
    , patronMov :: [Vector2D]
    , periodoMov :: Int
    , contador :: Int
    , indicePatron :: Int
    , tiempoMuerte :: Maybe Float
    , puedeMorir :: Bool
    } deriving (Eq, Show)

-- Plataforma
data Plataforma = Plataforma BoundingBox
    deriving (Eq, Show)

-- Meta
data Meta = Meta
    { posMeta :: Vector2D
    } deriving (Eq, Show)

-- Lados de colision
data LadoColision = Abajo | Arriba | Izquierda | Derecha
    deriving (Eq, Ord, Show)

-- Clase Objeto
class Objeto a where
    posicion :: a -> Vector2D
    boundingBox :: a -> BoundingBox
    animar :: Float -> a -> a
    animar _ = id

-- Instancia de Plataforma
instance Objeto Plataforma where
    posicion (Plataforma (x,y,_,_)) = (x,y)
    boundingBox (Plataforma caja) = caja

-- Instancia de Meta
instance Objeto Meta where
    posicion (Meta pos) = pos
    boundingBox (Meta (x,y)) = (x,y,70,80)
{-
-- Instancia de Enemigo
instance Objeto Enemigo where
    posicion e = posEnemigo e

    boundingBox e =
        let (x,y) = posEnemigo e
            (w,h) = dimEnemigo e
            (ox,oy,ow,oh) = hitOffset e
        in (x - w/2 + w*ox,
            y - h/2 + h*oy,
            w*ow,
            h*oh)

    animar dt e =
        e { posEnemigo = sumaVectores (posEnemigo e)
                (escalarVector dt (velEnemigo e)) }
-}
-- Comprueba si dos cajas se solapan
solapan :: BoundingBox -> BoundingBox -> Bool
solapan (x1,y1,w1,h1) (x2,y2,w2,h2) =
    x1+w1 > x2 && x2+w2 > x1 &&
    y1+h1 > y2 && y2+h2 > y1

-- Comprueba si dos objetos colisionan
colisionaCon :: (Objeto a, Objeto b) => a -> b -> Bool
colisionaCon a b =
    solapan (boundingBox a) (boundingBox b)

-- Comprueba si colisiona con alguno de una lista
colisionaConAlguno :: (Objeto a, Objeto b) => a -> [b] -> Bool
colisionaConAlguno objeto = any (colisionaCon objeto)

-- Calcula el lado de B por el que choca A
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xA,yA,wA,hA) (xB,yB,wB,hB) =
    snd (minimumBy (comparing fst)
        [ ((xA+wA)-xB, Abajo)
        , ((xB+wB)-xA, Arriba)
        , ((yB+hB)-yA, Izquierda)
        , ((yA+hA)-yB, Derecha)
        ])

--Tarea 4
instance Objeto Enemigo where
    posicion e = posEnemigo e

    boundingBox e =
        let (x, y) = posEnemigo e
            (w, h) = dimEnemigo e
            (ox, oy, ow, oh) = hitOffset e
        in (x - w/2 + w*ox, y - h/2 + h*oy, w*ow, h*oh)

    animar dt e
        | null (patronMov e) = e
        | contador e >= periodoMov e =
            let nuevoIndice = (indicePatron e + 1) `mod` length (patronMov e)
                nuevaVel = patronMov e !! nuevoIndice
            in e { indicePatron = nuevoIndice
                 , velEnemigo = nuevaVel
                 , posEnemigo = sumaVectores (posEnemigo e)
                       (escalarVector (realToFrac dt) nuevaVel)
                 , contador = 0
                 }
        | otherwise =
            e { posEnemigo = sumaVectores (posEnemigo e)
                    (escalarVector (realToFrac dt) (velEnemigo e))
              , contador = contador e + 1
              }

