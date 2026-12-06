module Sprites
    ( Sprites(..)
    , nombreFrame
    , cargarImagen
    , cargarSecuencia
    , buscarFrames
    , elegirFrame
    , cargarSprites
    ) where

import Graphics.Gloss
import Graphics.Gloss.Juicy
import qualified Data.Map as M
import Codec.Picture
import Nivel
import Tipos
import Jugador

-- Guarda los fotogramas de cada entidad y los sprites generales.
data Sprites = Sprites
    { acciones :: M.Map String (M.Map Accion [Picture])
    , plataforma :: [Picture]
    , fondo :: [Picture]
    , meta :: [Picture]
    }

-- Construye el nombre de un fotograma con tres cifras.
nombreFrame :: FilePath -> Int -> FilePath
nombreFrame prefijo n =
    prefijo ++ completar n ++ ".png"
  where
    completar n
        | n < 10    = "00" ++ show n
        | n < 100   = "0" ++ show n
        | otherwise = show n

-- Carga una imagen y la escala al tamaño indicado.
cargarImagen :: FilePath -> Float -> Float -> IO (Maybe Picture)
cargarImagen ruta ancho alto = do
    resultado <- readImage ruta
    case resultado of
        Left _ -> return Nothing
        Right imagen -> do
            let imagenRGBA = convertRGBA8 imagen
                picture = fromImageRGBA8 imagenRGBA
                w = imageWidth imagenRGBA
                h = imageHeight imagenRGBA
            return (Just (scale
                (ancho / fromIntegral w)
                (alto / fromIntegral h)
                picture))

-- Carga una secuencia de imágenes hasta encontrar la primera que falte.
cargarSecuencia :: FilePath -> Float -> Float -> IO [Picture]
cargarSecuencia prefijo ancho alto = aux 1
  where
    aux n = do
        imagen <- cargarImagen (nombreFrame prefijo n) ancho alto
        case imagen of
            Nothing -> return []
            Just picture -> do
                siguientes <- aux (n + 1)
                return (picture : siguientes)

-- Busca los fotogramas de una entidad y una acción.
buscarFrames :: String -> Accion -> Sprites -> [Picture]
buscarFrames clave accion sprites =
    M.findWithDefault [] accion
        (M.findWithDefault M.empty clave (acciones sprites))

-- Selecciona un fotograma cíclicamente.
elegirFrame :: Float -> [Picture] -> Picture
elegirFrame _ [] = blank
elegirFrame fase fs =
    fs !! (floor fase `mod` length fs)

cargarSprites :: Int -> NivelData -> IO Sprites
cargarSprites n nd = do

    -- Sprites del jugador
    caminar <- cargarSecuencia "sprites/player/walk/walk" 60 90
    parado <- cargarSecuencia "sprites/player/stop/stop" 60 90
    subir <- cargarSecuencia "sprites/player/jump_up/jump" 40 90
    caer <- cargarSecuencia "sprites/player/jump_down/jump" 40 90
    agachar <- cargarSecuencia "sprites/player/crouch/crouch" 40 90

    -- Sprites del nivel
    let base = "levels/" ++ show n ++ "/sprites/"

    plataformas <- cargarSecuencia
        (base ++ "platform/platform") 160 60

    fondosNivel <- cargarSecuencia
        (base ++ "background/back") 1000 600

    metas <- cargarSecuencia
        (base ++ "meta/meta") 100 60

    -- Sprites de los enemigos
    enemigos <- mapM cargarEnemigo (tiposEnemigo nd)
    let accionesJugador = M.fromList
            [ (Caminar, caminar)
            , (Parado, parado)
            , (SaltarSubiendo, subir)
            , (SaltarCayendo, caer)
            , (Agachar, agachar)
            ]
        accionesEnemigos = M.fromList enemigos

        todasAcciones = M.insert "jugador"
            accionesJugador accionesEnemigos
    return Sprites
        { acciones = todasAcciones
        , plataforma = plataformas
        , fondo = fondosNivel
        , meta = metas
        }
  where
    cargarEnemigo tipo = do
        frames <- cargarSecuencia
            ("levels/" ++ show n ++ "/sprites/enemies/"
                ++ tipo ++ "/caminar/" ++ tipo)
            100 100
        return (tipo, M.fromList [(Caminar, frames)])