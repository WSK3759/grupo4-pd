module Sprites
    ( Sprites(..)
    , nombreFrame
    , cargarImagen
    , cargarSecuencia
    , buscarFrames
    , elegirFrame
    , cargarSprites
    ) where

import Tipos (Accion(..))
import Jugador
import Nivel (NivelData, tiposEnemigo)

import qualified Data.Map as M
import Control.Exception (catch, IOException)

import Graphics.Gloss
    ( Picture(..), scale
    , BitmapFormat(..), RowOrder(..), PixelFormat(..)
    , bitmapOfForeignPtr
    )

-- Para leer y convertir las imágenes PNG
import qualified Codec.Picture as JP

-- Importamos Data.Vector para acceder a los píxeles de JuicyPixels y convertirlos en imágenes de Gloss
import qualified Data.Vector.Storable as V

-- Almacena las secuencias de imágenes utilizadas en un nivel.
data Sprites = Sprites
    { acciones   :: M.Map String (M.Map Accion [Picture])
    , plataforma :: [Picture]
    , fondo      :: [Picture]
    , meta       :: [Picture]
    }

-- 1. nombreFrame -> Construye la ruta de un fotograma numerado con tres cifras
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n = prefijo ++ ceros ++ numero ++ ".png"
    where
        numero = show n
        ceros = replicate (max 0 (3 - length numero)) '0'
    
-- 2. cargarSecuencia -> Carga los fotogramas consecutivos hasta que falta uno
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = aux 1
    where
        -- Carga el fotograma n y continúa con el siguiente.
        aux :: Int -> IO [Picture]
        aux n = do
            resultado <- cargarImagen (nombreFrame prefijo n) ancho alto

            case resultado of
                Nothing -> return []
                Just img -> do
                    resto <- aux (n+1)
                    return (img:resto)

-- Func Auxiliar: cargarImagen -> Carga una imagen y la escala a las dimensiones indicadas
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto =
    catch cargar manejarError
    where
        -- Lee y convierte la imagen PNG en un Picture de Gloss.
        cargar :: IO (Maybe Picture)
        cargar = do
            resultado <- JP.readImage ruta
            
            case resultado of
                Left _ -> return Nothing
                Right img -> do
                    let imagen = JP.convertRGBA8 img

                        w = JP.imageWidth imagen
                        h = JP.imageHeight imagen

                        (ptr,_) = V.unsafeToForeignPtr0
                                    (JP.imageData imagen)

                        formato = BitmapFormat TopToBottom PxRGBA

                        dibujo = bitmapOfForeignPtr
                                    w h formato ptr True

                        sx = ancho / fromIntegral w
                        sy = alto / fromIntegral h

                    return (Just (scale sx sy dibujo))

        -- Devuelve Nothing ante un error de entrada/salida.
        manejarError :: IOException -> IO (Maybe Picture)
        manejarError _ = return Nothing

-- 3. buscarFrames -> Busca los fotogramas asociados a una entidad y una acción
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sprites = M.findWithDefault [] accion accionesEntidad
    where
        accionesEntidad = M.findWithDefault M.empty clave (acciones sprites)
    
-- 4. elegirFrame -> Selecciona un fotograma de forma cíclica
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ [] = Blank
elegirFrame fase fs
    | isNaN fase || isInfinite fase = Blank
    | otherwise                     = fs !! indice
    where
        indice = floor fase `mod` length fs


-- Func Auxiliar 1: Devuelve el prefijo de los sprites del jugador según su acción
prefijoJugador :: Accion -> FilePath
prefijoJugador Caminar =
    "sprites/player/walk/walk"
prefijoJugador Parado =
    "sprites/player/stop/stop"
prefijoJugador SaltarSubiendo =
    "sprites/player/jump_up/jump"
prefijoJugador SaltarCayendo =
    "sprites/player/jump_down/jump"
prefijoJugador Agachar =
    "sprites/player/crouch/crouch"

-- Func Auxiliar 2: Carga los sprites de un tipo de enemigo de un nivel
cargarTipoEnemigo :: Int -> String -> IO (String, M.Map Accion [Picture])
cargarTipoEnemigo n tipo = do
    let prefijo = "levels/" ++ show n ++ "/sprites/enemies/" ++ tipo ++ "/caminar/" ++ tipo
    
    frames <- cargarSecuencia prefijo 100 100
    
    return (tipo, M.singleton Caminar frames)

-- Func Auxiliar 3: Carga la secuencia de imágenes de una acción del jugador
cargarAccionJugador :: Accion -> IO (Accion, [Picture])
cargarAccionJugador accion = do
    let (w,h) = dimensionesJugador accion
    frames <- cargarSecuencia (prefijoJugador accion) w h
    return (accion,frames)

-- Func Auxiliar 4: cargarSprites -> Carga todos los sprites necesarios para un nivel
cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nd = do
    let rutaBase = "levels/" ++ show n ++ "/sprites/"

    framesJugador <- mapM cargarAccionJugador [Caminar, Parado, SaltarSubiendo, SaltarCayendo, Agachar]

    framesEnemigos <- mapM (cargarTipoEnemigo n) (tiposEnemigo nd)

    framesPlataforma <- cargarSecuencia (rutaBase ++ "platform/platform") 160 60

    framesFondo <- cargarSecuencia (rutaBase ++ "background/back") 1000 600

    framesMeta <- cargarSecuencia (rutaBase ++ "meta/meta") 100 60

    let dicJugador = M.fromList framesJugador
        dicAcciones = M.fromList (("jugador",dicJugador):framesEnemigos)

    return Sprites { acciones = dicAcciones, plataforma = framesPlataforma, fondo = framesFondo, meta = framesMeta }
