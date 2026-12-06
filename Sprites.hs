module Sprites
    ( Sprites(..)
    , nombreFrame, cargarImagen, cargarSecuencia, cargarSprites
    , buscarFrames, elegirFrame
    ) where

import Graphics.Gloss (Picture, blank, scale, bitmapOfForeignPtr,
                       BitmapFormat(..), RowOrder(..), PixelFormat(..))
import qualified Data.Map as Map

-- Importaciones justificadas: el enunciado (Subtarea 9) pide leer las imagenes
-- con JuicyPixels (readImage) y pasarlas a Gloss con bitmapOfForeignPtr, que
-- necesita un ForeignPtr: se obtiene con unsafeToForeignPtr0 del paquete vector.
import Codec.Picture (readImage, convertRGBA8, Image(..), PixelRGBA8)
import qualified Data.Vector.Storable as V (unsafeToForeignPtr0)

import Tipos (Accion(..))
import Nivel (NivelData(..))
import Jugador (dimensionesJugador)

------------------------------------------------
-- Bloque 4 - Entrada/salida, sprites y bucle de juego (3.4 puntos)
------------------------------------------------

-- SUBTAREA 9 - Sprites (0.75 puntos)

-- Imagenes de un nivel: fotogramas de cada accion de cada entidad
-- ("jugador" o el tipo de un enemigo), mas plataforma, fondos y meta.
data Sprites = Sprites
    { acciones   :: Map.Map String (Map.Map Accion [Picture])
    , plataforma :: [Picture]
    , fondo      :: [Picture]
    , meta       :: [Picture]
    }


-- nombreFrame
-- Nombre del fichero de un fotograma: prefijo, numero con 3 cifras y ".png".
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n = prefijo ++ relleno ++ digitos ++ ".png"
    where
        digitos = show n
        relleno = replicate (3 - length digitos) '0'

-- aPicture (auxiliar, no exportada)
-- Convierte una imagen RGBA en una Picture de Gloss escalada al tamano dado.
-- Nothing si la imagen no tiene pixeles.
aPicture :: Float -> Float -> Image PixelRGBA8 -> Maybe Picture
aPicture ancho alto img
    | w <= 0 || h <= 0 = Nothing
    | otherwise        = Just (scale (ancho / fromIntegral w) (alto / fromIntegral h) bitmap)
    where
        w         = imageWidth img
        h         = imageHeight img
        (fptr, _) = V.unsafeToForeignPtr0 (imageData img)
        bitmap    = bitmapOfForeignPtr w h (BitmapFormat TopToBottom PxRGBA) fptr True

-- cargarImagen
-- Lee una imagen con JuicyPixels y la escala al ancho y alto dados.
-- Nothing si el fichero no existe o no es una imagen valida.
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto = do
    resultado <- readImage ruta
    return (case resultado of
        Left _    -> Nothing
        Right din -> aPicture ancho alto (convertRGBA8 din))

-- cargarSecuencia
-- Carga prefijo001.png, prefijo002.png... hasta que falte uno.
-- La lista es vacia si no existe ni el primero.
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = desde 1
    where
        desde :: Int -> IO [Picture]
        desde n = do
            imagen <- cargarImagen (nombreFrame prefijo n) ancho alto
            case imagen of
                Nothing -> return []
                Just p  -> do
                    resto <- desde (n + 1)
                    return (p : resto)

-- buscarFrames
-- Fotogramas de una entidad ("jugador" o el tipo de un enemigo) en una
-- accion; la lista vacia si no existen.
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sprites =
    Map.findWithDefault [] accion (Map.findWithDefault Map.empty clave (acciones sprites))

-- elegirFrame
-- Fotograma floor fase de la lista, de forma ciclica; blank si la lista es vacia.
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ [] = blank
elegirFrame fase fs = fs !! (floor fase `mod` length fs)

-- prefijoJugador (auxiliar, no exportada)
-- Prefijo de los ficheros de cada accion del jugador (las carpetas
-- jump_up y jump_down usan el prefijo jump).
prefijoJugador :: Accion -> FilePath
prefijoJugador Caminar        = "sprites/player/walk/walk"
prefijoJugador Parado         = "sprites/player/stop/stop"
prefijoJugador SaltarSubiendo = "sprites/player/jump_up/jump"
prefijoJugador SaltarCayendo  = "sprites/player/jump_down/jump"
prefijoJugador Agachar        = "sprites/player/crouch/crouch"

-- cargarAccionJugador (auxiliar, no exportada)
-- Carga los fotogramas de una accion del jugador con el tamano de su caja.
cargarAccionJugador :: Accion -> IO (Accion, [Picture])
cargarAccionJugador a = do
    frames <- cargarSecuencia (prefijoJugador a) ancho alto
    return (a, frames)
    where
        (ancho, alto) = dimensionesJugador a

-- cargarEnemigo (auxiliar, no exportada)
-- Carga la accion Caminar (100x100) de un tipo de enemigo del nivel.
cargarEnemigo :: FilePath -> String -> IO (String, Map.Map Accion [Picture])
cargarEnemigo base tipo = do
    frames <- cargarSecuencia (base ++ "enemies/" ++ tipo ++ "/caminar/" ++ tipo) 100 100
    return (tipo, Map.singleton Caminar frames)

-- cargarSprites
-- Carga todas las imagenes de un nivel: las cinco acciones del jugador, la
-- plataforma (160x60), los fondos (1000x600), la meta (100x60) y la accion
-- Caminar (100x100) de cada tipo de enemigo del nivel.
cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nd = do
    delJugador <- mapM cargarAccionJugador [minBound .. maxBound]
    imgsPlat   <- cargarSecuencia (base ++ "platform/platform") 160 60
    imgsFondo  <- cargarSecuencia (base ++ "background/back") 1000 600
    imgsMeta   <- cargarSecuencia (base ++ "meta/meta") 100 60
    enemigos   <- mapM (cargarEnemigo base) (tiposEnemigo nd)
    return Sprites
        { acciones   = Map.insert "jugador" (Map.fromList delJugador) (Map.fromList enemigos)
        , plataforma = imgsPlat
        , fondo      = imgsFondo
        , meta       = imgsMeta
        }
    where
        base = "levels/" ++ show n ++ "/sprites/"
