
module Render
    ( dibujarObjeto, dibujarHUD
    , mensajeEstado, dibujarMundo
    ) where


import Graphics.Gloss
import Tipos
import Objeto
import qualified Jugador as J -- importa el módulo Jugador, pero para utilizar sus elementos escribe J
import Mundo
import Nivel 
import Sprites

import qualified Data.Map as M

------------------------------------------------
-- Bloque 3 - Gloss: del mapa al mundo jugable
------------------------------------------------

-- SUBTAREA 6B - Del mundo a la pantalla (0.75 puntos)

-- dibujarObjeto
-- Dibuja un objeto como un rectangulo del color indicado.
-- Utiliza su caja de colision para obtener la posicion y el tamaño.
dibujarObjeto :: Objeto a => Color -> a -> Picture
dibujarObjeto col objeto =
    translate (x + w/2) (y + h/2)
        (color col (rectangleSolid w h))
    where
        (x,y,w,h) = boundingBox objeto


-- dibujarHUD
-- Muestra las vidas y los puntos del jugador en pantalla.
-- dibujarHUD :: Jugador -> Picture
-- dibujarHUD j =
--     translate (-380) 270
--         (scale 0.15 0.15
--             (text ("Vidas: " ++ show (vidas j) ++
--                    "   Puntos: " ++ show (puntuacion j))))

-- dibujarHUD
-- Utilizamos una importacion cualificada de Jugador (J).
{-
dibujarHUD :: J.Jugador -> Picture
dibujarHUD j =
    translate (-380) 270
        (scale 0.15 0.15
            (text ("Vidas: " ++ show (J.vidas j)
                ++ "   Puntos: " ++ show (J.puntuacion j))))
-}

-- mensajeEstado
-- Devuelve el mensaje correspondiente al estado del juego.
-- Si estamos jugando, no hay ningun mensaje.
{-
mensajeEstado :: EstadoJuego -> Maybe String
mensajeEstado Jugando = Nothing
mensajeEstado PierdeVida = Just "PIERDE VIDA (R para reiniciar)"
mensajeEstado GameOver = Just "GAME OVER"
mensajeEstado NivelCompletado = Just "NIVEL COMPLETADO"
-}

-- dibujarMundo
-- Dibuja todos los elementos del mundo, el HUD y el mensaje de estado.
-- La camara se desplaza para seguir la posicion del jugador.
{-
dibujarMundo :: Mundo -> Picture
dibujarMundo mundo = pictures
    [
      -- Escena del juego desplazada con la posicion del jugador.
      translate (-px) (-py) (pictures
        [ pictures (map (dibujarObjeto (greyN 0.5)) (plataformasM mundo))
        , pictures (map (dibujarObjeto green) (metasM mundo))
        , pictures (map (dibujarObjeto red) (enemigosM mundo))
        , dibujarObjeto blue (jugadorM mundo)
        ])

      -- El HUD permanece fijo en la pantalla.
    , dibujarHUD (jugadorM mundo)

      -- Mostramos un mensaje solo si el estado lo necesita.
    , case mensajeEstado (estadoM mundo) of
        Nothing -> Blank
        Just msg -> translate (-250) 0
                        (scale 0.3 0.3 (color black (text msg)))
    ]
    where
        (px,py) = posicion (jugadorM mundo)
-}


-- TAREA 4 - BQ4 - SUBTAREA 10:
-- Func Auxiliar: Coloca una imagen en el centro de la caja de un objeto
centrarCaja :: Objeto a => a -> Picture -> Picture
centrarCaja obj =
    translate (x + w/2) (y + h/2)
    where
        (x,y,w,h) = boundingBox obj

-- Func Auxiliar: Dibuja una plataforma con su sprite o un rectángulo alternativo
dibujarPlataforma :: Sprites -> Plataforma -> Picture
dibujarPlataforma ss p = case plataforma ss of
    [] -> dibujarObjeto (greyN 0.5) p
    fs -> centrarCaja p (elegirFrame 0 fs)

-- Func Auxiliar: Dibuja una meta seleccionando su fotograma de animación
dibujarMeta :: Sprites -> Float -> Meta -> Picture
dibujarMeta ss fase m = case meta ss of
    [] -> dibujarObjeto green m
    fs -> centrarCaja m (elegirFrame fase fs)


-- Func Auxiliar: Dibuja al jugador según su acción, fase y dirección.
dibujarJugador :: Sprites -> J.Jugador -> Picture
dibujarJugador ss j =
    case frames of
        [] -> dibujarObjeto blue j
        _  -> translate x y (scale direccion 1 (elegirFrame (J.faseAnim j) frames))
    where
        frames = buscarFrames "jugador" (J.elegirAccion j) ss
        (x,y) = J.posJugador j
        direccion
            | J.mirandoDcha j = 1
            | otherwise = -1


-- Func Auxiliar: Dibuja un enemigo utilizando su tipo, tamaño y velocidad
dibujarEnemigo :: NivelData -> Sprites -> Float -> Enemigo -> Picture
dibujarEnemigo nd ss fase e = case frames of
    [] -> dibujarObjeto red e
    _  -> translate x y (scale (direccion * w/100) (h/100) (elegirFrame fase frames))
    where
        (x,y) = posEnemigo e
        (w,h) = dimEnemigo e
        (vx,_) = velEnemigo e

        direccion
            | vx < 0 = -1
            | otherwise = 1

        frames = case M.lookup (idEnemigo e) (enemigosData nd) of
            Nothing -> []
            Just datos -> buscarFrames (tipoSprite datos) Caminar ss
        
-- Func Auxiliar: elementoCiclico -> Selecciona un elemento de una lista de forma cíclica
elementoCiclico :: Int -> [a] -> Maybe a
elementoCiclico _ [] = Nothing
elementoCiclico n xs = Just (xs !! (n `mod` length xs))

-- Func Auxiliar: Dibuja los fondos alrededor de la cámara horizontal
dibujarFondos :: Mundo -> Picture
dibujarFondos m = pictures (map dibujarTramo [tramo-1, tramo, tramo+1])
    where
        cx = camaraX m

        tramo :: Int
        tramo = floor (cx / 1000)

        indices = fondos (nivelM m)
        imagenes = fondo (spritesM m)

        -- Dibuja un tramo de fondo de 1000 unidades.
        dibujarTramo :: Int -> Picture
        dibujarTramo k = translate (fromIntegral k * 1000 + 500) 0
                (case buscarFondo k of
                    Nothing -> color (greyN 0.9) (rectangleSolid 1000 600)
                    Just img -> img)
        
        -- Selecciona el fondo indicado para un tramo.
        buscarFondo :: Int -> Maybe Picture
        buscarFondo k = do
            indice <- elementoCiclico k indices
            elementoCiclico indice imagenes

-- Func Auxiliar: Muestra el nivel, las vidas y los puntos en pantalla
dibujarHUD :: Mundo -> Picture
dibujarHUD m = pictures [ translate 0 275 (color (makeColor 0 0 0 0.7) (rectangleSolid 1000 50)), 
    translate (-475) 265 (scale 0.17 0.17 (color white (text contenido)))]
    where
        j = jugadorM m
        contenido = "Nivel: " ++ show (nivelNum m) ++ "    Vidas: " ++ show (J.vidas j) ++ "    Puntos: " ++ show (J.puntuacion j)

-- Func Auxiliar: Devuelve el mensaje asociado al estado del juego
mensajeEstado :: EstadoJuego -> Maybe String
mensajeEstado Jugando = Nothing
mensajeEstado PierdeVida = Just "HAS PERDIDO UNA VIDA"
mensajeEstado GameOver = Just "GAME OVER"
mensajeEstado NivelCompletado = Just "NIVEL COMPLETADO"

-- Func Auxiliar: Dibuja el mensaje del estado actual sobre la escena
dibujarMensaje :: EstadoJuego -> Picture
dibujarMensaje estado = case mensajeEstado estado of
    Nothing -> Blank
    Just msg -> pictures
        [ color (makeColor 0 0 0 0.7) (rectangleSolid 650 110), 
        translate (-280) (-15) (scale 0.25 0.25 (color white (text msg)))
        ]

-- Funcion Principal del modulo Render.hs: Dibuja la escena completa, el HUD y el estado del juego.
dibujarMundo :: Mundo -> Picture
dibujarMundo m = pictures [ 
    translate (negate (camaraX m)) 0
        (pictures
            [ dibujarFondos m, pictures (map (dibujarPlataforma ss) (plataformasM m))
            , pictures (map (dibujarMeta ss fase) (metasM m))
            , pictures (map (dibujarEnemigo nd ss fase) esVivos)
            , dibujarJugador ss (jugadorM m)
            ]
        ), dibujarHUD m, dibujarMensaje (estadoM m)]
    where
        ss = spritesM m
        nd = nivelM m
        fase = tiempoM m * 10
        esVivos = M.elems (enemigosVivos (enemigosM m))