
module Dibujo (dibujarMundo) where

import Graphics.Gloss
import qualified Data.Map as M

import Mundo (Mundo(..), camaraX)
import Jugador
    ( posJugador, vidas, puntuacion, faseAnim
    , mirandoDcha, elegirAccion
    )
import Objeto (Objeto(..), Plataforma, Meta, Enemigo(..), enemigosVivos)
import Nivel (NivelData(..), DatosEnemigo(..))
import Sprites
    ( Sprites(..), Accion(..), buscarFrames, elegirFrame )
import Tipos (EstadoJuego(..), BoundingBox)

-- ---------------------------------------------------------------------
-- PIEZAS SIN PUNTUACION (NECESARIAS PARA QUE EL JUEGO FUNCIONE)
-- ---------------------------------------------------------------------

-- Dibujo del mundo

-- Funcion: dibujarMundo
-- Dibuja todos los elementos del nivel y la interfaz.

dibujarMundo :: Mundo -> Picture
dibujarMundo m =
    pictures
        [ dibujarFondos m
        , translate (-camaraX m) 0
            (pictures
                (map (dibujarPlataforma (spritesM m)) (plataformasM m)
                ++ map (dibujarMeta m) (metasM m)
                ++ map (dibujarEnemigo m)
                       (M.elems (enemigosVivos (enemigosM m)))
                ++ [dibujarJugador m]))
        , dibujarHUD m
        , dibujarMensaje m
        ]


-- Funcion auxiliar: dibujarCaja
-- Dibuja una imagen ajustada a una caja.
-- Si no hay imagen, utiliza un rectangulo de color.

dibujarCaja :: Color -> Float -> Float -> BoundingBox
            -> [Picture] -> Float -> Picture
dibujarCaja col ancho alto (x,y,w,h) frames fase =
    translate (x + w/2) (y + h/2) $
        case frames of
            [] -> color col (rectangleSolid w h)
            _  -> scale (w/ancho) (h/alto)
                    (elegirFrame fase frames)


-- Funcion auxiliar: dibujarFondos
-- Repite los fondos cada 1000 unidades.

dibujarFondos :: Mundo -> Picture
dibujarFondos m
    | null imagenes =
        color (makeColorI 180 220 255 255)
              (rectangleSolid 1000 600)

    | otherwise =
        pictures
            [ translate (fromIntegral k * 1000 + 500 - camaraX m)
                        0 (imagenes !! indice)
            | k <- [centro - 1 .. centro + 1]
            , let numero = indices !! (k `mod` length indices)
            , let indice = numero `mod` length imagenes
            ]
    where
        imagenes = fondo (spritesM m)
        indices = case fondos (nivelM m) of
            [] -> [0]
            xs -> xs
        centro = floor (camaraX m / 1000)


-- Funcion auxiliar: dibujarPlataforma
-- Dibuja una plataforma usando su caja de colision.

dibujarPlataforma :: Sprites -> Plataforma -> Picture
dibujarPlataforma ss p =
    dibujarCaja (makeColorI 110 75 40 255) 160 60
                (boundingBox p) (plataforma ss) 0


-- Funcion auxiliar: dibujarMeta
-- Dibuja la animacion de la meta.

dibujarMeta :: Mundo -> Meta -> Picture
dibujarMeta m objetivo =
    dibujarCaja red 100 60
                (boundingBox objetivo)
                (meta (spritesM m))
                (tiempoM m * 6)


-- Funcion auxiliar: dibujarEnemigo
-- Dibuja al enemigo con su tamaño y direccion.

dibujarEnemigo :: Mundo -> Enemigo -> Picture
dibujarEnemigo m e =
    translate x y $
        scale escalaX (alto / 100) imagen
    where
        (x,y) = posEnemigo e
        (ancho,alto) = dimEnemigo e
        (vx,_) = velEnemigo e

        escalaX
            | vx < 0 = -ancho / 100
            | otherwise = ancho / 100

        clave = case M.lookup (idEnemigo e)
                              (enemigosData (nivelM m)) of
            Nothing -> idEnemigo e
            Just datos -> tipoSprite datos

        frames = buscarFrames clave Caminar (spritesM m)

        imagen = case frames of
            [] -> color red (rectangleSolid 100 100)
            _  -> elegirFrame (tiempoM m * 8) frames


-- Funcion auxiliar: dibujarJugador
-- Dibuja al personaje y lo refleja si mira a la izquierda.

dibujarJugador :: Mundo -> Picture
dibujarJugador m =
    translate x y $
        scale direccion 1 imagen
    where
        j = jugadorM m
        (x,y) = posJugador j
        accion = elegirAccion j
        frames = buscarFrames "jugador" accion (spritesM m)

        direccion
            | mirandoDcha j = 1
            | otherwise = -1

        imagen = case frames of
            [] -> color blue (rectangleSolid 60 90)
            _  -> elegirFrame (faseAnim j) frames


-- Funcion auxiliar: dibujarHUD
-- Muestra el nivel, las vidas y los puntos.

dibujarHUD :: Mundo -> Picture
dibujarHUD m =
    pictures
        [ translate 0 278 $
            color (makeColorI 20 30 55 220)
                  (rectangleSolid 1000 44)
        , escribir (-470) 267 0.14 white
            ("Nivel: " ++ show (nivelNum m))
        , escribir (-250) 267 0.14 white
            ("Vidas: " ++ show (vidas j))
        , escribir 100 267 0.14 white
            ("Puntos: " ++ show (puntuacion j))
        ]
    where
        j = jugadorM m


-- Funcion auxiliar: dibujarMensajedónde
-- Muestra un mensaje segun el estado del juego.

dibujarMensaje :: Mundo -> Picture
dibujarMensaje m =
    case estadoM m of
        PierdeVida ->
            escribir (-180) 80 0.3 red "Has perdido una vida"

        GameOver ->
            escribir (-170) 80 0.5 red "GAME OVER"

        NivelCompletado ->
            escribir (-230) 80 0.3 green "Nivel completado"

        Jugando -> Blank


-- Funcion auxiliar: escribir
-- Dibuja un texto en la posicion indicada.

escribir :: Float -> Float -> Float -> Color -> String -> Picture
escribir x y tam col mensaje =
    translate x y $
        scale tam tam $
            color col (text mensaje)
