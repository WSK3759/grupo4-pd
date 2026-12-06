module Jugador
    ( Jugador
    , posJugador, velJugador, vidas, puntuacion
    , faseAnim, mirandoDcha, agachado
    , crearJugador, reaparecer, mover
    , perderVida, sumarPuntos, estadoSiguiente
    , elegirAccion, dimensionesJugador
    , gravedad, aplicarGravedad, estaEnSuelo
    , moverYResolver, resolverCaida, tocaMeta
    , correr, pararX, saltar, agachar, levantar
    , resolverColisionEnemigos
    ) where

import Data.List (find)
import qualified Data.Map as Map

import Tipos
import Objeto (Objeto(..), Plataforma(..), Meta, Enemigo(..), LadoColision(..),
               solapan, colisionaCon, ladoColision, enemigosVivos)

------------------------------------------------
-- Bloque 3 - Fisica y enemigos (1.5 puntos)
------------------------------------------------

-- Representa un jugador: posicion (centro), velocidad, vidas, puntuacion,
-- fase de la animacion y si mira a la derecha o esta agachado.
-- El constructor no se exporta.
data Jugador = Jugador
    { posJugador  :: Vector2
    , velJugador  :: Vector2
    , vidas       :: Int
    , puntuacion  :: Int
    , faseAnim    :: Float
    , mirandoDcha :: Bool
    , agachado    :: Bool
    }
    deriving (Eq, Show)

-- crearJugador
-- Crea un jugador en reposo en la posicion dada, con las vidas y puntos
-- indicados, mirando a la derecha, con faseAnim = 0 y sin agachar.
crearJugador :: Vector2 -> Int -> Int -> Jugador
crearJugador pos v p = Jugador pos (0, 0) v p 0 True False

-- reaparecer
-- Coloca al jugador en una nueva posicion con velocidad (0,0).
reaparecer :: Vector2 -> Jugador -> Jugador
reaparecer pos j = j { posJugador = pos, velJugador = (0, 0) }

-- mover
-- Desplaza la posicion del jugador (dx, dy) unidades.
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j = j { posJugador = (x + dx, y + dy) }
    where
        (x, y) = posJugador j

-- perderVida
-- Resta una vida al jugador sin que pueda tener vidas negativas.
perderVida :: Jugador -> Jugador
perderVida j = j { vidas = max 0 (vidas j - 1) }

-- sumarPuntos
-- Suma una cantidad de puntos a la puntuacion actual.
sumarPuntos :: Int -> Jugador -> Jugador
sumarPuntos n j = j { puntuacion = puntuacion j + n }

-- estadoSiguiente
-- Determina el estado del juego segun las vidas,
-- si recibe dano o si llega a la meta.
estadoSiguiente :: Jugador -> Bool -> Bool -> EstadoJuego
estadoSiguiente j recibioDano llegaAMeta
    | vidas j <= 0 = GameOver
    | recibioDano  = PierdeVida
    | llegaAMeta   = NivelCompletado
    | otherwise    = Jugando


-- elegirAccion
-- Accion que realiza el jugador, comprobando por este orden: subiendo
-- (vy > 1), cayendo (vy < 0), agachado, parado (vx == 0) y, si no, caminando.
elegirAccion :: Jugador -> Accion
elegirAccion j
    | vy > 1     = SaltarSubiendo
    | vy < 0     = SaltarCayendo
    | agachado j = Agachar
    | vx == 0    = Parado
    | otherwise  = Caminar
    where
        (vx, vy) = velJugador j

-- dimensionesJugador
-- Ancho y alto de la caja del jugador segun su accion: 60x90 andando
-- o parado, 40x90 saltando o agachado.
dimensionesJugador :: Accion -> Vector2
dimensionesJugador Caminar        = (60, 90)
dimensionesJugador Parado         = (60, 90)
dimensionesJugador SaltarSubiendo = (40, 90)
dimensionesJugador SaltarCayendo  = (40, 90)
dimensionesJugador Agachar        = (40, 90)


-- La posicion del objeto es el centro del jugador. Su caja de colision
-- esta centrada en ese punto y sus dimensiones dependen de su accion.
instance Objeto Jugador where
    posicion = posJugador

    boundingBox j = (x - w/2, y - h/2, w, h)
        where
            (x, y) = posJugador j
            (w, h) = dimensionesJugador (elegirAccion j)


-- SUBTAREA 6 - El jugador y la fisica (0.75 puntos)

-- Aceleracion vertical (hacia abajo) en unidades por segundo al cuadrado.
gravedad :: Float
gravedad = -400

-- aplicarGravedad
-- Actualiza la velocidad vertical: vy := vy + gravedad * dt.
aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j = j { velJugador = (vx, vy + gravedad * dt) }
    where
        (vx, vy) = velJugador j

-- estaEnSuelo
-- Comprueba si alguna plataforma solapa con una franja de 2 unidades de alto
-- justo debajo de la caja del jugador (del mismo ancho que ella).
estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j = any (\(Plataforma caja) -> solapan franja caja) ps
    where
        (bx, by, bw, _) = boundingBox j
        franja          = (bx, by - 2, bw, 2)

-- resolverEjeX (auxiliar, no exportada)
-- Si el jugador colisiona con alguna plataforma (la primera de la lista),
-- lo pega al lateral por el que avanzaba y anula su velocidad horizontal.
resolverEjeX :: [Plataforma] -> Jugador -> Jugador
resolverEjeX ps j = case find (colisionaCon j) ps of
    Nothing -> j
    Just (Plataforma (xp, _, wp, _))
        | vx > 0    -> j { posJugador = (xp - ancho / 2, y), velJugador = (0, vy) }
        | vx < 0    -> j { posJugador = (xp + wp + ancho / 2, y), velJugador = (0, vy) }
        | otherwise -> j
    where
        (_, _, ancho, _) = boundingBox j
        (_, y)           = posJugador j
        (vx, vy)         = velJugador j

-- resolverEjeY (auxiliar, no exportada)
-- Si el jugador colisiona con alguna plataforma (la primera de la lista),
-- aterriza encima de ella (vy <= 0) o golpea con el techo (vy > 0),
-- y anula su velocidad vertical.
resolverEjeY :: [Plataforma] -> Jugador -> Jugador
resolverEjeY ps j = case find (colisionaCon j) ps of
    Nothing -> j
    Just (Plataforma (_, yp, _, hp))
        | vy <= 0   -> j { posJugador = (x, yp + hp + alto / 2), velJugador = (vx, 0) }
        | otherwise -> j { posJugador = (x, yp - alto / 2), velJugador = (vx, 0) }
    where
        (_, _, _, alto) = boundingBox j
        (x, _)          = posJugador j
        (vx, vy)        = velJugador j

-- actualizaAnimacion (auxiliar, no exportada)
-- Actualiza faseAnim segun la accion resultante y mirandoDcha segun el signo
-- de la velocidad horizontal que tenia el jugador antes de resolver colisiones.
actualizaAnimacion :: Float -> Jugador -> Jugador
actualizaAnimacion vxAntes j = j { faseAnim = fase', mirandoDcha = mira }
    where
        fase  = faseAnim j
        fase' = case elegirAccion j of
            SaltarSubiendo | fase < 2 -> fase + 0.1
            SaltarCayendo  | fase < 5 -> fase + 0.1
            Caminar                   -> fase + 0.2
            _                         -> fase
        mira
            | vxAntes > 0 = True
            | vxAntes < 0 = False
            | otherwise   = mirandoDcha j

-- moverYResolver
-- Avanza al jugador dt segundos resolviendo por separado el eje X y el eje Y
-- contra las plataformas, y despues actualiza su animacion.
moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps =
    actualizaAnimacion vx0
        (resolverEjeY ps (mover 0 (vy0 * dt) (resolverEjeX ps (mover (vx0 * dt) 0 j))))
    where
        (vx0, vy0) = velJugador j

-- resolverCaida
-- Si el jugador ha caido por debajo de y = -1000 pierde una vida
-- y devuelve True; en otro caso lo devuelve sin cambios y False.
resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
    | y < -1000 = (perderVida j, True)
    | otherwise = (j, False)
    where
        (_, y) = posJugador j

-- tocaMeta
-- Comprueba si el jugador colisiona con alguna meta.
tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta j ms = any (colisionaCon j) ms

-- correr
-- Fija la velocidad horizontal del jugador y hace que deje de estar agachado.
correr :: Float -> Jugador -> Jugador
correr v j = j { velJugador = (v, vy), agachado = False }
    where
        (_, vy) = velJugador j

-- pararX
-- Anula la velocidad horizontal del jugador.
pararX :: Jugador -> Jugador
pararX j = j { velJugador = (0, vy) }
    where
        (_, vy) = velJugador j

-- saltar
-- Si el jugador esta en el suelo, salta: vy := 300, faseAnim := 0 y se levanta.
saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
    | estaEnSuelo ps j = j { velJugador = (vx, 300), faseAnim = 0, agachado = False }
    | otherwise        = j
    where
        (vx, _) = velJugador j

-- agachar
-- Si el jugador esta en el suelo, se detiene y se agacha.
agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
    | estaEnSuelo ps j = j { velJugador = (0, 0), agachado = True }
    | otherwise        = j

-- levantar
-- El jugador deja de estar agachado y reinicia su animacion.
levantar :: Jugador -> Jugador
levantar j = j { agachado = False, faseAnim = 0 }


-- SUBTAREA 7 (parte en este modulo) - Enemigos

-- resolverColisionEnemigos
-- Resuelve el choque del jugador con el primer enemigo vivo (el de menor clave)
-- que colisiona con el. Si lo pisa y puede morir, lo mata en el instante t,
-- rebota y gana 100 puntos (sin dano). En cualquier otro caso pierde una vida
-- y sale despedido (con dano). Si no choca con ninguno, todo queda igual.
resolverColisionEnemigos :: Float -> Jugador -> Map.Map Int Enemigo
                         -> (Jugador, Map.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es =
    case Map.toList (Map.filter (colisionaCon j) (enemigosVivos es)) of
        []        -> (j, es, False)
        ((k, e):_) -> case ladoColision (boundingBox j) (boundingBox e) of
            Arriba | puedeMorir e -> (rebota j, Map.adjust (matar t) k es, False)
            _                     -> (despedido j e, es, True)

-- matar (auxiliar, no exportada)
-- Marca a un enemigo como muerto en el instante dado.
matar :: Float -> Enemigo -> Enemigo
matar t e = e { tiempoMuerte = Just t }

-- rebota (auxiliar, no exportada)
-- El jugador rebota tras pisar a un enemigo: vy := 200 y +100 puntos.
rebota :: Jugador -> Jugador
rebota j = (sumarPuntos 100 j) { velJugador = (vx, 200) }
    where
        (vx, _) = velJugador j

-- despedido (auxiliar, no exportada)
-- El jugador pierde una vida y sale despedido en horizontal alejandose
-- del enemigo, con velocidad (signum dx * 150, 100).
despedido :: Jugador -> Enemigo -> Jugador
despedido j e = (perderVida j) { velJugador = (signum dx * 150, 100) }
    where
        (xj, _) = posJugador j
        (xe, _) = posEnemigo e
        dx      = xj - xe