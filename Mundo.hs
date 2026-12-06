module Mundo
    ( Mundo(..)
    , posInicial, camaraX
    , construirMundo, actualizarMundo
    , guardarHistorial, deshacer
    , manejarEvento
    ) where

import qualified Data.Map as Map
import Graphics.Gloss.Interface.IO.Game (Event(..), Key(..), SpecialKey(..), KeyState(..))

import Tipos (EstadoJuego(..), Vector2)
import Objeto (Objeto(animar), Plataforma, Meta, Enemigo)
import Jugador
import Nivel (NivelData(..), gridAPlataformas, metasDesdeMatriz, enemigosDesdeMatriz)
import Sprites (Sprites)
import qualified Pila as P

------------------------------------------------
-- Bloque 4 - Entrada/salida, sprites y bucle de juego (3.4 puntos)
------------------------------------------------

-- SUBTAREA 10 - El juego: mundo, niveles encadenados y puntuacion (1.65 puntos)

-- Estado completo del juego en un instante: el jugador, los enemigos,
-- los objetos fijos del nivel, el tiempo y el estado de la partida.
data Mundo = Mundo
    { jugadorM    :: Jugador
    , enemigosM   :: Map.Map Int Enemigo
    , plataformasM :: [Plataforma]
    , metasM      :: [Meta]
    , tiempoM     :: Float
    , estadoM     :: EstadoJuego
    , esperaM     :: Maybe Float          -- instante en que se perdio la ultima vida
    , nivelNum    :: Int
    , nivelM      :: NivelData
    , spritesM    :: Sprites
    , historialM  :: P.Pila Vector2       -- posiciones anteriores (para deshacer)
    , registradaM :: Bool                 -- ya se anoto la puntuacion final?
    }


-- Posicion en la que aparece (y reaparece) el jugador.
posInicial :: Vector2
posInicial = (90, 200)

-- camaraX
-- Coordenada x sobre la que se centra la camara: la del jugador.
camaraX :: Mundo -> Float
camaraX = fst . posJugador . jugadorM

-- construirMundo
-- Mundo inicial de un nivel: el jugador en posInicial con las vidas y puntos
-- dados, y los enemigos, plataformas y metas construidos desde la matriz.
construirMundo :: Int -> NivelData -> Int -> Int -> Sprites -> Mundo
construirMundo n nd v p ss = Mundo
    { jugadorM     = crearJugador posInicial v p
    , enemigosM    = enemigosDesdeMatriz (enemigosData nd) m
    , plataformasM = gridAPlataformas m
    , metasM       = metasDesdeMatriz (metaOffset nd) m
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
        m = matrizNivel nd

-- pasoJugando (auxiliar, no exportada)
-- Un paso con el estado Jugando: gravedad, movimiento del jugador contra las
-- plataformas, animacion de los enemigos, choques con enemigos y, si no ha
-- habido dano por enemigo, caida al vacio. El tiempo (anterior al paso) se
-- usa como instante de muerte de un enemigo y de perdida de vida.
pasoJugando :: Float -> Mundo -> Mundo
pasoJugando dt m = m { jugadorM = j4, enemigosM = es2, estadoM = estado, esperaM = espera }
    where
        t                = tiempoM m
        j1               = aplicarGravedad dt (jugadorM m)
        j2               = moverYResolver dt j1 (plataformasM m)
        es1              = Map.map (animar dt) (enemigosM m)
        (j3, es2, danio) = resolverColisionEnemigos t j2 es1
        (j4, cayo)       = if danio then (j3, False) else resolverCaida j3
        estado           = estadoSiguiente j4 (danio || cayo) (tocaMeta j4 (metasM m))
        espera
            | estado == PierdeVida = Just t
            | otherwise            = esperaM m

-- pasoEspera (auxiliar, no exportada)
-- Un paso con el estado PierdeVida: si han pasado 3 segundos desde que se
-- perdio la vida (con el tiempo anterior al paso), el jugador reaparece en
-- posInicial y vuelve el estado Jugando; si no, no cambia nada.
pasoEspera :: Mundo -> Mundo
pasoEspera m = case esperaM m of
    Just t0 | tiempoM m - t0 >= 3 -> m { jugadorM = reaparecer posInicial (jugadorM m)
                                       , estadoM  = Jugando
                                       , esperaM  = Nothing }
            | otherwise           -> m
    Nothing                       -> m { esperaM = Just (tiempoM m) }

-- actualizarMundo
-- Avanza el mundo dt segundos segun su estado. Siempre suma dt al tiempo.
-- Con GameOver y NivelCompletado no cambia nada mas.
actualizarMundo :: Float -> Mundo -> Mundo
actualizarMundo dt m = nuevo { tiempoM = tiempoM m + dt }
    where
        nuevo = case estadoM m of
            Jugando    -> pasoJugando dt m
            PierdeVida -> pasoEspera m
            _          -> m

-- guardarHistorial
-- Apila la posicion actual del jugador en el historial (solo interfaz de Pila).
guardarHistorial :: Mundo -> Mundo
guardarHistorial m = m { historialM = P.apila (posJugador (jugadorM m)) (historialM m) }

-- deshacer
-- Lleva al jugador, en reposo, a la ultima posicion del historial y la
-- desapila. Si el historial es vacio, no hace nada.
deshacer :: Mundo -> Mundo
deshacer m
    | P.esVacia h = m
    | otherwise   = m { jugadorM   = reaparecer (P.cima h) (jugadorM m)
                      , historialM = P.desapila h }
    where
        h = historialM m

-- conJugador (auxiliar, no exportada)
-- Aplica una funcion al jugador del mundo.
conJugador :: (Jugador -> Jugador) -> Mundo -> Mundo
conJugador f m = m { jugadorM = f (jugadorM m) }

-- manejarEvento
-- Teclado: flechas izquierda/derecha pulsadas corren (guardando antes la
-- posicion en el historial) y soltadas paran; flecha arriba salta; flecha
-- abajo pulsada agacha y soltada levanta; la tecla u deshace. Si el estado
-- no es Jugando, no hace nada.
manejarEvento :: Event -> Mundo -> Mundo
manejarEvento ev m
    | estadoM m /= Jugando = m
    | otherwise            = case ev of
        EventKey (SpecialKey KeyRight) Down _ _ -> conJugador (correr 140) (guardarHistorial m)
        EventKey (SpecialKey KeyLeft)  Down _ _ -> conJugador (correr (-140)) (guardarHistorial m)
        EventKey (SpecialKey KeyRight) Up _ _   -> conJugador pararX m
        EventKey (SpecialKey KeyLeft)  Up _ _   -> conJugador pararX m
        EventKey (SpecialKey KeyUp)    Down _ _ -> conJugador (saltar (plataformasM m)) m
        EventKey (SpecialKey KeyDown)  Down _ _ -> conJugador (agachar (plataformasM m)) m
        EventKey (SpecialKey KeyDown)  Up _ _   -> conJugador levantar m
        EventKey (Char 'u') Down _ _            -> deshacer m
        EventKey (Char 'U') Down _ _            -> deshacer m
        _                                       -> m