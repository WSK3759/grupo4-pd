
module Objeto
    ( Objeto(..), Plataforma(..), Meta(..), Enemigo(..)
    , LadoColision(..)
    , solapan, colisionaCon, colisionaConAlguno
    , ladoColision
    , vivo, enemigosVivos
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

-- TAREA 4 - BQ2 - SUBTAREA 5: Del fichero de nivel a los objetos del mundo
-- Cabecera del nivel ampliada con DatosEnemigo, NivelData y ErrorNivel
data Enemigo = Enemigo
    { idEnemigo    :: String
    , posEnemigo   :: Vector2D
    , velEnemigo   :: Vector2D
    , dimEnemigo   :: Vector2D -- se llama dimEnemigo para no colapsar con tamEnemigo
    , hitOffSet    :: BoundingBox
    , patronMov    :: [Vector2D]
    , periodoMov   :: Int
    , contador     :: Int
    , indicePatron :: Int
    , tiempoMuerte :: Maybe Float
    , puedeMorir   :: Bool
    } deriving (Eq, Show)

-- SUBTAREA 3 - Tipos de objetos del juego

-- Representa una plataforma mediante su caja de colision.
data Plataforma = Plataforma BoundingBox
    deriving (Eq, Show)

-- Representa una meta mediante su posicion.
data Meta = Meta
    { posMeta :: Vector2D }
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

    boundingBox e = (x - w/2 + w*ox, y - h/2 + h*oy, w*ow, h*oh)
        where
            (x,y) = posEnemigo e
            (w,h) = dimEnemigo e
            (ox, oy, ow, oh) = hitOffSet e
    
    -- TAREA 4 - BQ3 - SUBTAREA 5: Enemigos
    -- 1. animar -> Desplaza al enemigo siguiendo su patrón cíclico de velocidades.
    animar dt e
        | null (patronMov e) = e
        | contador e >= periodoMov e = e { indicePatron = nuevoIndice, velEnemigo = nuevaVelocidad, posEnemigo = nuevaPosicion nuevaVelocidad, contador = 0 }
        | otherwise = e { posEnemigo = nuevaPosicion (velEnemigo e), contador = contador e + 1 }
        where
            nuevoIndice = (indicePatron e + 1) `mod` length (patronMov e)
            nuevaVelocidad = patronMov e !! nuevoIndice

            nuevaPosicion :: Vector2D -> Vector2D
            nuevaPosicion v = sumaVectores (posEnemigo e) (escalarVector dt v)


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

-- TAREA 4 - BQ3 - SUBTAREA 5: Enemigos
-- 2. vivo -> Dado un Enemigo, comprueba si sigue vivo
vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || tiempoMuerte e == Nothing

-- 3. enemigosVivos -> Dado un diccionario (Int, Enemigo), filtra el diccionario conservando únicamente los enemigos vivos
enemigosVivos :: M.Map Int Enemigo -> M.Map Int Enemigo
enemigosVivos = M.filter vivo

-- Definición Auxiliar: Representa el lado por el que se produce una colisión
data LadoColision = Arriba
                  | Abajo
                  | Izquierda
                  | Derecha
                  deriving (Eq, Show)

-- Func Auxiliar: ladoColision -> Determina el lado de la segunda caja por el que choca la primera
ladoColision :: BoundingBox -> BoundingBox -> LadoColision
ladoColision (xa,ya,wa,ha) (xb,yb,wb,hb)
    | menor == abajo     = Abajo
    | menor == arriba    = Arriba
    | menor == izquierda = Izquierda
    | otherwise          = Derecha
    where
        abajo     = ya + ha - yb
        arriba    = yb + hb - ya
        izquierda = xa + wa - xb
        derecha   = xb + wb - xa
        menor = minimum [abajo, arriba, izquierda, derecha]
