
module Objeto
    ( Objeto(..), Plataforma(..), Meta(..), Enemigo(..)
    , solapan, colisionaCon, colisionaConAlguno
    , vivo, enemigosVivos
    , LadoColision(..), ladoColision
    ) where

import Tipos
import qualified Data.Map as M

------------------------------------------------
-- Bloque 1 - Definicion de tipos (3.0 puntos)
------------------------------------------------

-- SUBTAREA 3 - Una clase de tipos para los objetos del juego

-- Define las operaciones comunes a todos los objetos del juego.
class Objeto a where
  posicion    :: a -> Vector2D
  boundingBox :: a -> BoundingBox
  animar      :: Float -> a -> a
  animar _ = id                    -- método con implementación por defecto


-- SUBTAREA 2 - Registros: jugador, enemigos y estado del juego

-- Representa un enemigo con su identificador, posicion,
-- velocidad, tamaño y tipo de enemigo.
-- data Enemigo = Enemigo
--     { idEnemigo   :: String
--     , posEnemigo  :: Vector2D
--     , velEnemigo  :: Vector2D
--     , tamEnemigo  :: Vector2D
--     , tipoEnemigo :: TipoEnemigo
--     }
--     deriving (Eq, Show)


-- TAREA 4 - ACTUALIZACIÓN DE TIPOS

-- Representa un enemigo con su posicion, movimiento y caracteristicas.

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
    }
    deriving (Eq, Show)



-- SUBTAREA 3 - Tipos de objetos del juego

-- Representa una plataforma mediante su caja de colision.
-- data Plataforma = Plataforma BoundingBox
--     deriving (Eq, Show)
-- tarea 4
newtype Plataforma = Plataforma BoundingBox
    deriving (Eq, Show)

-- Representa una meta mediante su posicion.
-- data Meta = Meta
--     { posMeta :: Vector2D }
--     deriving (Eq, Show)
-- tarea 4
newtype Meta = Meta
    { posMeta :: Vector2 }
    deriving (Eq, Show)


-- SUBTAREA 3 - Instancias de la clase Objeto

-- Una plataforma tiene como posicion el origen de su caja.
instance Objeto Plataforma where
    posicion (Plataforma (x,y,_,_)) = (x,y)
    boundingBox (Plataforma caja) = caja

-- La meta tiene una caja de tamaño 70x80 (Meta en (x, y) = (x, y, 70, 80))
instance Objeto Meta where
    posicion = posMeta
    boundingBox m = (x,y,70,80)
        where
            (x,y) = posMeta m

-- La caja del enemigo esta centrada en su posicion.
-- Al animarlo actualizamos su posicion usando su velocidad.
instance Objeto Enemigo where
    posicion = posEnemigo

    -- boundingBox e = (x-w/2, y-h/2, w, h)
    --     where
    --         (x,y) = posEnemigo e
    --         (w,h) = tamEnemigo e

    -- tarea 4 cambia boundingBox

    -- Calcula la caja de colision a partir del tamaño y el hitOffset.
    boundingBox e = (x - w/2 + w*ox, y - h/2 + h*oy, w*ow, h*oh)
        where
            (x,y) = posEnemigo e
            (w,h) = dimEnemigo e
            (ox,oy,ow,oh) = hitOffset e


    -- animar dt e = e
    --     {
    --         posEnemigo = sumaVectores (posEnemigo e)
    --                                   (escalarVector dt (velEnemigo e))
    --     }
    -- Funcion: animar
    -- Mueve al enemigo siguiendo su patron de velocidades.

    animar dt e
        | null (patronMov e) = e
        | contador e >= periodoMov e = e
            { indicePatron = siguiente
            , velEnemigo = nuevaVelocidad
            , posEnemigo = sumaVectores (posEnemigo e)
                                         (escalarVector dt nuevaVelocidad)
            , contador = 0
            }
        | otherwise = e
            { posEnemigo = sumaVectores (posEnemigo e)
                                         (escalarVector dt (velEnemigo e))
            , contador = contador e + 1
            }
        where
            siguiente = (indicePatron e + 1) `mod` length (patronMov e)
            nuevaVelocidad = patronMov e !! siguiente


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


-- Funcion: ladoColision
-- Indica por que lado de la segunda caja choca la primera.

data LadoColision = Abajo | Arriba | Izquierda | Derecha
    deriving (Eq, Show)

ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xa,ya,wa,ha) (xb,yb,wb,hb)
    | solAbajo == menor = Abajo
    | solArriba == menor = Arriba
    | solIzq == menor = Izquierda
    | otherwise = Derecha
    where
        solIzq = xa + wa - xb
        solDer = xb + wb - xa
        solArriba = yb + hb - ya
        solAbajo = ya + ha - yb

        menor = minimum [solAbajo, solArriba, solIzq, solDer]

-- ---------------------------------------------------------------------
-- BLOQUE 3 - FISICA Y ENEMIGOS 
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 7 - ENEMIGOS 
-- ---------------------------------------------------------------------

-- Funcion: vivo
-- Comprueba si un enemigo sigue vivo.

vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || tiempoMuerte e == Nothing

-- Funcion: enemigosVivos
-- Devuelve solamente los enemigos que siguen vivos.

enemigosVivos :: M.Map Int Enemigo -> M.Map Int Enemigo
enemigosVivos enemigos = M.filter vivo enemigos
