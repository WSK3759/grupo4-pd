
module Sprites
    ( Accion(..), Sprites(..), nombreFrame
    , cargarImagen, cargarSecuencia, buscarFrames
    , elegirFrame, cargarSprites
    ) where

import Graphics.Gloss (Picture(..), scale)
import Graphics.Gloss.Data.Bitmap
    (bitmapOfForeignPtr, BitmapFormat(..), RowOrder(..), PixelFormat(..))

import Codec.Picture
    (readImage, convertRGBA8, imageWidth, imageHeight, imageData)

import qualified Data.Vector.Storable as V
import Control.Exception (IOException, catch)

import qualified Data.Map as M

import Nivel (NivelData(..))
-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 9 - SPRITES (0.75 puntos)
-- ---------------------------------------------------------------------

-- Representa las posibles acciones del jugador.
data Accion = Caminar
            | SaltarSubiendo
            | SaltarCayendo
            | Agachar
            | Parado
            deriving (Eq, Ord, Show)


-- Almacena las animaciones de personajes y elementos del nivel.
data Sprites = Sprites
    { acciones   :: M.Map String (M.Map Accion [Picture])
    , plataforma :: [Picture]
    , fondo      :: [Picture]
    , meta       :: [Picture]
    }


-- Funcion: nombreFrame
-- Genera el nombre de una imagen con tres cifras.

nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n =
    prefijo ++ ceros ++ show n ++ ".png"
    where
        ceros = replicate (max 0 (3 - length (show n))) '0'


-- cargarImagen
-- Lee una imagen PNG y la escala al tamaño indicado
-- Devuelve Nothing si no puede cargarla.

cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto = catch leer errorLectura
    where
        leer = do
            resultado <- readImage ruta
            case resultado of
                Left _ -> return Nothing
                Right img -> do
                    let imagen = convertRGBA8 img
                        w = imageWidth imagen
                        h = imageHeight imagen
                        datos = V.force (imageData imagen)
                        (ptr, _, _) = V.unsafeToForeignPtr datos
                        dibujo = bitmapOfForeignPtr w h
                            (BitmapFormat TopToBottom PxRGBA) ptr True
                    return (Just (scale (ancho / fromIntegral w)
                                        (alto / fromIntegral h) dibujo))

        errorLectura :: IOException -> IO (Maybe Picture)
        errorLectura _ = return Nothing


-- Funcion: cargarSecuencia
-- Carga los fotogramas consecutivos hasta encontrar uno que no existe.

cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = cargar 1
    where
        cargar n = do
            imagen <- cargarImagen (nombreFrame prefijo n) ancho alto
            case imagen of
                Nothing -> return []
                Just foto -> do
                    resto <- cargar (n + 1)
                    return (foto : resto)


-- Funcion: buscarFrames
-- Busca los fotogramas de un personaje para una accion.
-- Si no existen, devuelve una lista vacia.

buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sprites =
    M.findWithDefault [] accion accionesEntidad
    where
        accionesEntidad =
            M.findWithDefault M.empty clave (acciones sprites)


-- Funcion: elegirFrame
-- Elige un fotograma ciclicamente segun la fase.
-- Si no hay fotogramas, devuelve Blank.

elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ [] = Blank
elegirFrame fase fs = fs !! (floor fase `mod` length fs)


-- Funcion: cargarSprites
-- Carga las imagenes del jugador y de un nivel.

cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nivel = do
    spritesJugador <- mapM cargarAnimacion
        [ (Caminar, "walk/walk", 60, 90)
        , (Parado, "stop/stop", 60, 90)
        , (SaltarSubiendo, "jump_up/jump", 40, 90)
        , (SaltarCayendo, "jump_down/jump", 40, 90)
        , (Agachar, "crouch/crouch", 40, 90)
        ]

    spritesEnemigos <- mapM cargarEnemigo (tiposEnemigo nivel)

    spritesPlataforma <-
        cargarSecuencia (ruta ++ "platform/platform") 160 60

    spritesFondo <-
        cargarSecuencia (ruta ++ "background/back") 1000 600

    spritesMeta <-
        cargarSecuencia (ruta ++ "meta/meta") 100 60

    let todasAcciones =
            M.fromList (("jugador", M.fromList spritesJugador)
                        : spritesEnemigos)

    return (Sprites todasAcciones spritesPlataforma
                    spritesFondo spritesMeta)

    where
        ruta = "levels/" ++ show n ++ "/sprites/"

        cargarAnimacion :: (Accion, FilePath, Float, Float)
                       -> IO (Accion, [Picture])
        cargarAnimacion (accion, carpeta, ancho, alto) = do
            frames <- cargarSecuencia
                ("sprites/player/" ++ carpeta) ancho alto
            return (accion, frames)

        cargarEnemigo :: String
                     -> IO (String, M.Map Accion [Picture])
        cargarEnemigo tipo = do
            let carpeta = ruta ++ "enemies/" ++ tipo
                           ++ "/caminar/" ++ tipo
            frames <- cargarSecuencia carpeta 100 100
            return (tipo, M.singleton Caminar frames)

