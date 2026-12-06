module Mundo
    ( Mundo(..), posInicial
    , construirMundo
    , actualizarMundo
    , guardarHistorial
    , deshacer
    , manejarEvento
    , camaraX
    ) where


import Tipos
import Objeto
import Jugador
import Nivel
import Sprites

import qualified Data.Map as M
import qualified PilaTA as P

import Graphics.Gloss.Interface.Pure.Game
------------------------------------------------
-- Bloque 3 - Gloss: del mapa al mundo jugable
------------------------------------------------

-- SUBTAREA 6C - El mundo y su paso de simulacion
-- Definiciones proporcionadas por el profesor

-- Representa el mundo completo del juego
data Mundo = Mundo
    { jugadorM     :: Jugador
    , enemigosM    :: M.Map Int Enemigo
    , plataformasM :: [Plataforma]
    , metasM       :: [Meta]
    , tiempoM      :: Float
    , estadoM      :: EstadoJuego
    , esperaM      :: Maybe Float
    , nivelNum     :: Int
    , nivelM       :: NivelData
    , spritesM     :: Sprites
    , historialM   :: P.Pila Vector2D
    , registradaM  :: Bool
    }

-- Crea el mundo inicial a partir de los datos de un nivel
{-
mundoInicial :: NivelData -> Mundo
mundoInicial nd = Mundo
    { jugadorM     = crearJugador (60,120)
    , enemigosM    = enemigosDesdeGrid g
    , plataformasM = gridAPlataformas g
    , metasM       = metasDesdeGrid g
    , estadoM      = Jugando
    , nivelM       = nd
    }
    where
        g = gridNivel nd
-}

-- SUBTAREA 6C - El mundo y su paso de simulacion

-- actualizarMundo
-- Actualiza las posiciones del jugador y los enemigos y comprueba
-- si hay colisiones para determinar el siguiente estado del juego.
{-
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m
  | estadoM m /= Jugando = m
  | otherwise = m
      { jugadorM  = jugadorFinal
      , enemigosM = enemigos'
      , estadoM   = estadoSiguiente jugadorFinal hayDanio tocaMeta
      }
  where
    jugadorMovido = moverJugador dt (jugadorM m)
    enemigos'     = map (animar dt) (enemigosM m)
    hayDanio      = colisionaConAlguno jugadorMovido enemigos'
    tocaMeta      = colisionaConAlguno jugadorMovido (metasM m)
    jugadorFinal  = if hayDanio then perderVida jugadorMovido else jugadorMovido
-}

-- Modificación Tarea 4 - BQ4 - SUBTAREA 10
-- Aplica una transformación al jugador del mundo
modificarJugador :: (Jugador -> Jugador) -> Mundo -> Mundo
modificarJugador f m = m { jugadorM = f (jugadorM m) }
     
-- Modificación TAREA 4 - BQ4 - SUBTAREA 10
-- Procesa los eventos de teclado durante el juego. Reacciona al teclado: flechas fijan/anulan la velocidad, 'r' reinicia el nivel
manejarEvento :: Event -> Mundo -> Mundo
manejarEvento _ m
    | estadoM m /= Jugando = m

manejarEvento (EventKey (SpecialKey KeyLeft) Down _ _) m = modificarJugador (correr (-100)) (guardarHistorial m)

manejarEvento (EventKey (SpecialKey KeyRight) Down _ _) m = modificarJugador (correr 100) (guardarHistorial m)

manejarEvento (EventKey (SpecialKey KeyLeft) Up _ _) m = modificarJugador pararX m

manejarEvento (EventKey (SpecialKey KeyRight) Up _ _) m = modificarJugador pararX m

manejarEvento (EventKey (SpecialKey KeyUp) Down _ _) m = modificarJugador (saltar (plataformasM m)) m

manejarEvento (EventKey (SpecialKey KeyDown) Down _ _) m = modificarJugador (agachar (plataformasM m)) m

manejarEvento (EventKey (SpecialKey KeyDown) Up _ _) m = modificarJugador levantar m

manejarEvento (EventKey (Char 'u') Down _ _) m = deshacer m

manejarEvento (EventKey (Char 'U') Down _ _) m = deshacer m

manejarEvento _ m = m                   


-- TAREA 4 - BQ4 - SUBTAREA 10: El juego: mundo, niveles encadenados y puntuación

-- Definición de constante: Posición inicial del jugador en cada nivel
posInicial :: Vector2D
posInicial = (90,200)

-- 1. construirMundo -> Construye el mundo inicial de un nivel
construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss = Mundo
    { jugadorM     = crearJugador posInicial v p
    , enemigosM    = enemigosDesdeMatriz (enemigosData nd) g
    , plataformasM = gridAPlataformas g
    , metasM       = metasDesdeMatriz (metaOffset nd) g
    , tiempoM      = 0
    , estadoM      = Jugando
    , esperaM      = Nothing
    , nivelNum     = n
    , nivelM       = nd
    , spritesM     = ss
    , historialM   = P.vacia
    , registradaM  = False
    }
    where
        g = matrizNivel nd

-- Func Auxiliar 1: actualizarJugando -> Actualiza la simulación cuando el mundo está en estado Jugando
actualizarJugando :: Float -> Mundo -> Mundo
actualizarJugando dt m = m { jugadorM = jFinal, enemigosM = esFinal, estadoM = nuevoEstado, esperaM = nuevaEspera }
    where
        -- Aplicamos la gravedad
        jGravedad = aplicarGravedad dt (jugadorM m)

        -- Movemos al jugador y resolvemos las plataformas
        jMovido = moverYResolver dt jGravedad (plataformasM m)

        -- Animamos todos los enemigos
        esAnimados = M.map (animar dt) (enemigosM m)

        -- Resolvemos las colisiones con enemigos
        (jEnemigos, esFinal, danoEnemigo) = resolverColisionEnemigos (tiempoM m) jMovido esAnimados
        
        -- Solo comprobamos la caída si no hubo daño previo
        (jFinal, huboDano)
            | danoEnemigo = (jEnemigos, True)
            | otherwise = resolverCaida jEnemigos

        -- Comprobamos si el jugador alcanza la meta
        llegaMeta = tocaMeta jFinal (metasM m)

        -- Determinamos el estado del juego
        nuevoEstado = estadoSiguiente jFinal huboDano llegaMeta

        nuevaEspera
            | nuevoEstado == PierdeVida = Just (tiempoM m)
            | otherwise = Nothing

-- Func Auxiliar 2: actualizarPierdeVida -> Gestiona la espera y reaparición tras perder una vida
actualizarPierdeVida :: Mundo -> Mundo
actualizarPierdeVida m = case esperaM m of
    Just t0
        | tiempoM m - t0 >= 3 -> m { jugadorM = reaparecer posInicial (jugadorM m), estadoM = Jugando, esperaM = Nothing }
    _ -> m

-- 2. actualizarMundo -> Actualiza el mundo según su estado y el tiempo transcurrido
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m = mundoActualizado { tiempoM = tiempoM m + dt }
    where
        mundoActualizado = case estadoM m of
            Jugando -> actualizarJugando dt m
            PierdeVida -> actualizarPierdeVida m
            GameOver -> m
            NivelCompletado -> m


-- Func Auxiliar 3: Guarda la posición actual del jugador en el historial
guardarHistorial :: Mundo -> Mundo
guardarHistorial m = m { historialM = P.apila (posJugador (jugadorM m)) (historialM m) }

-- Func Auxiliar 4: Recupera la última posición almacenada en el historial
deshacer :: Mundo -> Mundo
deshacer m
    | P.esVacia historial = m
    | otherwise = m { jugadorM = reaparecer (P.cima historial) (jugadorM m), historialM = P.desapila historial }
    where
        historial = historialM m
    
-- Func Auxiliar 5: Devuelve la coordenada horizontal de la cámara
camaraX :: Mundo -> Float
camaraX = fst . posJugador . jugadorM