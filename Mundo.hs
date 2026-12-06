
module Mundo
    ( Mundo(..), posInicial, construirMundo
    , actualizarMundo, guardarHistorial, deshacer
    , manejarEvento, camaraX
    ) where

        
import qualified Data.Map as M
import qualified PilaTA as P

import Tipos (Vector2, EstadoJuego(..))
import Jugador
    ( Jugador, crearJugador, posJugador, vidas, reaparecer
    , aplicarGravedad, moverYResolver, resolverCaida
    , resolverColisionEnemigos, tocaMeta
    , correr, pararX, saltar, agachar, levantar
    )

import Objeto (Objeto(..), Enemigo, Plataforma, Meta)
import Nivel (NivelData(..), gridAPlataformas,
              metasDesdeMatriz, enemigosDesdeMatriz)
import Sprites (Sprites)

import Graphics.Gloss.Interface.Pure.Game
    ( Event(..), Key(..), SpecialKey(..), KeyState(..) )

-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 10 - EL JUEGO (1.65 puntos)
-- ---------------------------------------------------------------------

-- Representa toda la informacion de una partida.

data Mundo = Mundo
    { jugadorM      :: Jugador
    , enemigosM     :: M.Map Int Enemigo
    , plataformasM  :: [Plataforma]
    , metasM        :: [Meta]
    , tiempoM       :: Float
    , estadoM       :: EstadoJuego
    , esperaM       :: Maybe Float
    , nivelNum      :: Int
    , nivelM        :: NivelData
    , spritesM      :: Sprites
    , historialM    :: P.Pila Vector2
    , registradaM   :: Bool
    }


-- Posicion inicial del jugador.

posInicial :: Vector2
posInicial = (90, 200)


-- Funcion: construirMundo
-- Crea el mundo inicial de un nivel.

construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss =
    Mundo
        { jugadorM     = crearJugador posInicial v p
        , enemigosM    = enemigosDesdeMatriz
                             (enemigosData nd) (matrizNivel nd)
        , plataformasM = gridAPlataformas (matrizNivel nd)
        , metasM       = metasDesdeMatriz
                             (metaOffset nd) (matrizNivel nd)
        , tiempoM      = 0
        , estadoM      = Jugando
        , esperaM      = Nothing
        , nivelNum     = n
        , nivelM       = nd
        , spritesM     = ss
        , historialM   = P.vacia
        , registradaM  = False
        }


-- Funcion: actualizarMundo
-- Actualiza el mundo segun el tiempo transcurrido y el estado del juego.

actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m
    | estadoM m == Jugando =
        m { jugadorM = jugadorFinal
          , enemigosM = enemigosFinales
          , tiempoM = tiempoNuevo
          , estadoM = estadoNuevo
          , esperaM = esperaNueva
          }

    | estadoM m == PierdeVida =
        case esperaM m of
            Just t0
                | tiempoAnterior - t0 >= 3 ->
                    m { jugadorM = reaparecer posInicial (jugadorM m)
                      , tiempoM = tiempoNuevo
                      , estadoM = Jugando
                      , esperaM = Nothing
                      }
            _ -> m { tiempoM = tiempoNuevo }

    | otherwise =
        m { tiempoM = tiempoNuevo }

    where
        tiempoAnterior = tiempoM m
        tiempoNuevo = tiempoAnterior + dt

        -- Aplicamos gravedad y resolvemos el movimiento
        jugadorMovido =
            moverYResolver dt
                (aplicarGravedad dt (jugadorM m))
                (plataformasM m)

        -- Animamos todos los enemigos.
        enemigosMovidos =
            M.map (animar dt) (enemigosM m)

        -- Comprobamos los choques con enemigos
        (jugadorChoque, enemigosFinales, hayDanio) =
            resolverColisionEnemigos tiempoAnterior
                jugadorMovido enemigosMovidos

        -- Solo comprobamos la caida si no hubo daño
        (jugadorFinal, hayCaida) =
            if hayDanio
                then (jugadorChoque, False)
                else resolverCaida jugadorChoque

        perdioVida = hayDanio || hayCaida

        -- Determinamos el nuevo estado por prioridad
        estadoNuevo
            | vidas jugadorFinal <= 0 = GameOver
            | perdioVida = PierdeVida
            | tocaMeta jugadorFinal (metasM m) = NivelCompletado
            | otherwise = Jugando

        -- Guardamos el instante en que perdió una vida
        esperaNueva
            | estadoNuevo == PierdeVida = Just tiempoAnterior
            | otherwise = Nothing


-- Funcion: guardarHistorial
-- Guarda la posicion actual del jugador en la pila.

guardarHistorial :: Mundo -> Mundo
guardarHistorial m =
    m { historialM = P.apila (posJugador (jugadorM m))
                              (historialM m) }

-- Funcion: deshacer
-- Devuelve al jugador a su ultima posicion guardada.
-- Si no hay posiciones, deja el mundo igual.

deshacer :: Mundo -> Mundo
deshacer m
    | P.esVacia pila = m
    | otherwise =
        m { jugadorM = reaparecer (P.cima pila) (jugadorM m)
          , historialM = P.desapila pila
          }
    where
        pila = historialM m

-- ---------------------------------------------------------------------
-- PIEZAS SIN PUNTUACION (NECESARIAS PARA QUE EL JUEGO FUNCIONE)
-- ---------------------------------------------------------------------

-- Sprites y Mundo


-- Funcion: manejarEvento
-- Controla los movimientos del jugador mediante el teclado.

manejarEvento :: Event -> Mundo -> Mundo

-- Si no estamos jugando, ignoramos el teclado.
manejarEvento _ m
    | estadoM m /= Jugando = m

-- Flecha derecha: guardamos la posicion y corremos.
manejarEvento (EventKey (SpecialKey KeyRight) Down _ _) m =
    (guardarHistorial m)
        { jugadorM = correr 100 (jugadorM m) }

-- Flecha izquierda: guardamos la posicion y corremos.
manejarEvento (EventKey (SpecialKey KeyLeft) Down _ _) m =
    (guardarHistorial m)
        { jugadorM = correr (-100) (jugadorM m) }

-- Al soltar las flechas, paramos.
manejarEvento (EventKey (SpecialKey KeyRight) Up _ _) m =
    m { jugadorM = pararX (jugadorM m) }

manejarEvento (EventKey (SpecialKey KeyLeft) Up _ _) m =
    m { jugadorM = pararX (jugadorM m) }

-- Flecha arriba: saltar.
manejarEvento (EventKey (SpecialKey KeyUp) Down _ _) m =
    m { jugadorM = saltar (plataformasM m) (jugadorM m) }

-- Flecha abajo: agacharse.
manejarEvento (EventKey (SpecialKey KeyDown) Down _ _) m =
    m { jugadorM = agachar (plataformasM m) (jugadorM m) }

-- Al soltarla, levantarse.
manejarEvento (EventKey (SpecialKey KeyDown) Up _ _) m =
    m { jugadorM = levantar (jugadorM m) }

-- Tecla U: deshacer.
manejarEvento (EventKey (Char 'u') Down _ _) m =
    deshacer m

-- Cualquier otra tecla no hace nada.
manejarEvento _ m = m



-- Funcion: camaraX
-- Devuelve la coordenada horizontal del jugador.

camaraX :: Mundo -> Float
camaraX m = fst (posJugador (jugadorM m))
