module Render
    ( dibujarMundo
    ) where

import Graphics.Gloss
import qualified Data.Map as Map

import Tipos (EstadoJuego(..), Accion(..), BoundingBox)
import Objeto (Objeto(..), Plataforma(..), Meta(..), Enemigo(..), enemigosVivos)
import Jugador (Jugador, vidas, puntuacion, faseAnim, mirandoDcha, elegirAccion)
import Nivel (NivelData(..), DatosEnemigo(..))
import Sprites (Sprites(..), buscarFrames, elegirFrame)
import Mundo (Mundo(..), camaraX)

------------------------------------------------
-- Bloque 4 - Dibujo del mundo (piezas sin puntuacion)
------------------------------------------------

-- Ancho de cada panel de fondo (se repiten cada 1000 unidades).
anchoFondo :: Float
anchoFondo = 1000

-- dibujarCaja (auxiliar, no exportada)
-- Rectangulo de respaldo si no hay sprites cargados para un objeto.
dibujarCaja :: Color -> BoundingBox -> Picture
dibujarCaja col (x, y, w, h) =
    translate (x + w / 2) (y + h / 2) (color col (rectangleSolid w h))

-- dibujarFondos (auxiliar, no exportada)
-- Dibuja los fondos del nivel repetidos cada 1000 unidades, eligiendo
-- cada imagen por indice modulo el numero de fondos cargados.
dibujarFondos :: Mundo -> Picture
dibujarFondos m = pictures
    [ translate (fromIntegral k * anchoFondo) 0 (panel idx)
    | (k, idx) <- zip [0 :: Int ..] (fondos (nivelM m))
    ]
    where
        imgs = fondo (spritesM m)
        panel idx
            | null imgs = color (greyN 0.85) (rectangleSolid anchoFondo 600)
            | otherwise = imgs !! (idx `mod` length imgs)

-- dibujarPlataformas (auxiliar, no exportada)
-- Dibuja todas las plataformas usando su sprite o un rectangulo gris.
dibujarPlataformas :: Sprites -> [Plataforma] -> Picture
dibujarPlataformas ss ps = pictures (map una ps)
    where
        imgs = plataforma ss
        una (Plataforma caja@(x, y, w, h))
            | null imgs = dibujarCaja (greyN 0.5) caja
            | otherwise = translate (x + w / 2) (y + h / 2) (head imgs)

-- dibujarMetas
-- Dibuja las metas con su sprite animado, centrado en su caja.
-- Sin sprites, un rectangulo verde.
dibujarMetas :: Float -> Sprites -> [Meta] -> Picture
dibujarMetas t ss ms = pictures (map dibujar ms)
    where
        frames = meta ss
        dibujar met
            | null frames = dibujarCaja green (boundingBox met)
            | otherwise   = translate (bx + bw / 2 + ax) (by + bh / 2 + ay) (elegirFrame (t * 2) frames)
            where
                (ax, ay) = (0, 40)
                (bx, by, bw, bh) = boundingBox met


-- dibujarEnemigos
-- Dibuja los enemigos con su sprite de la accion Caminar, escalado por
-- (ancho/100, alto/100) y reflejado segun el signo de su velocidad horizontal.
-- El tipo de sprite sale de los datos del nivel. Sin sprites, un rectangulo rojo.
dibujarEnemigos :: Float -> Sprites -> Map.Map String DatosEnemigo -> Map.Map Int Enemigo -> Picture
dibujarEnemigos t ss datos es = pictures (map dibujar (Map.elems es))
    where
        dibujar e
            | null frames = dibujarCaja red (boundingBox e)
            | otherwise   = translate x y (scale (signo * w / 100) (h / 100) (elegirFrame (t * 10) frames))
            where
                (x, y) = posEnemigo e
                (w, h) = dimEnemigo e
                signo  = if fst (velEnemigo e) < 0 then -1 else 1
                tipo   = maybe "" tipoSprite (Map.lookup (idEnemigo e) datos)
                frames = buscarFrames tipo Caminar ss

-- dibujarJugador (auxiliar, no exportada)
-- Dibuja al jugador con el fotograma de su accion actual y reflejado si
-- mira a la izquierda.
dibujarJugador :: Sprites -> Jugador -> Picture
dibujarJugador ss j
    | null fs   = dibujarCaja blue (boundingBox j)
    | otherwise = translate x y (scale dir 1 frame)
    where
        (x, y) = posicion j
        dir    = if mirandoDcha j then 1 else -1
        fs     = buscarFrames "jugador" (elegirAccion j) ss
        frame  = elegirFrame (faseAnim j) fs

-- dibujarHUD (auxiliar, no exportada)
-- Muestra nivel, vidas y puntos fijos en la parte superior de la pantalla.
dibujarHUD :: Int -> Jugador -> Picture
dibujarHUD niv j =
    translate (-380) 265
        (scale 0.16 0.16
            (color black
                (text ("Nivel: " ++ show niv
                    ++ "   Vidas: " ++ show (vidas j)
                    ++ "   Puntos: " ++ show (puntuacion j)))))

-- mensajeEstado (auxiliar, no exportada)
-- Texto central segun el estado del juego (Nothing mientras se juega).
mensajeEstado :: EstadoJuego -> Maybe String
mensajeEstado Jugando         = Nothing
mensajeEstado PierdeVida      = Just "HAS PERDIDO UNA VIDA"
mensajeEstado GameOver        = Just "GAME OVER"
mensajeEstado NivelCompletado = Just "NIVEL COMPLETADO"

-- dibujarMundo
-- Dibuja fondos, plataformas, metas, enemigos vivos y jugador siguiendo
-- la camara en X, mas el HUD y el mensaje de estado si corresponde.
dibujarMundo :: Mundo -> Picture
dibujarMundo m = pictures
    [ translate (-camaraX m) 0 (pictures
        [ dibujarFondos m
        , dibujarPlataformas ss (plataformasM m)
        , dibujarMetas (tiempoM m) ss (metasM m)
        , dibujarEnemigos (tiempoM m) ss datos (enemigosVivos (enemigosM m))
        , dibujarJugador ss (jugadorM m)
        ])
    , dibujarHUD (nivelNum m) (jugadorM m)
    , case mensajeEstado (estadoM m) of
        Nothing  -> blank
        Just msg -> translate (-220) 0 (scale 0.3 0.3 (color red (text msg)))
    ]
    where
        ss    = spritesM m
        datos = enemigosData (nivelM m)