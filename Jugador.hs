module Jugador
    ( Jugador
    , posJugador
    , velJugador
    , vidas
    , puntuacion
    , faseAnim
    , mirandoDcha
    , agachado
    , crearJugador
    , perderVida
    , sumarPuntos
    , conVelocidad
    , moverJugador
    , estadoSiguiente
    , aplicarGravedad
    , estaEnSuelo
    , moverYResolver
    , resolverCaida
    , tocaMeta
    , correr
    , pararX
    , saltar
    , agachar
    , levantar
    , elegirAccion
    , dimensionesJugador
    , vivo
    , enemigosVivos
    , resolverColisionEnemigos
    ) where

import Tipos
import Objeto
import qualified Data.Map as Map

-- Representa al jugador con su posición, velocidad, vidas y puntuación.
data Jugador = Jugador
    { posJugador :: Vector2D
    , velJugador :: Vector2D
    , vidas :: Int
    , puntuacion :: Int
    , faseAnim :: Float
    , mirandoDcha :: Bool
    , agachado :: Bool
    } deriving (Eq, Show)

-- Define las operaciones de colisión y posición del jugador.
instance Objeto Jugador where
    posicion j = posJugador j
    boundingBox j =
        let (x, y) = posJugador j
            (ancho, alto) = dimensionesJugador (elegirAccion j)
        in (x - ancho / 2, y, ancho, alto)


dimensionesJugador :: Accion -> Vector2D
dimensionesJugador accion
    | accion == SaltarSubiendo || accion == SaltarCayendo || accion == Agachar = (40, 90)
    | otherwise = (60, 90)

crearJugador :: Vector2D -> Int -> Int -> Jugador
crearJugador pos v p = Jugador
    { posJugador = pos
    , velJugador = (0, 0)
    , vidas = v
    , puntuacion = p
    , faseAnim = 0
    , mirandoDcha = True
    , agachado = False
    }

-- Resta una vida al jugador sin permitir valores negativos.
perderVida :: Jugador -> Jugador
perderVida j = j { vidas = max 0 (vidas j - 1) }

-- Añade puntos a la puntuación del jugador.
sumarPuntos :: Int -> Jugador -> Jugador
sumarPuntos puntos j = j { puntuacion = puntuacion j + puntos }

-- Cambia la velocidad del jugador.
conVelocidad :: Vector2D -> Jugador -> Jugador
conVelocidad vel j = j { velJugador = vel }

-- Actualiza la posición del jugador según su velocidad y el tiempo transcurrido.
moverJugador :: Double -> Jugador -> Jugador
moverJugador dt j =
    j { posJugador = sumaVectores (posJugador j)
          (escalarVector dt (velJugador j)) }

-- Determina el estado del juego según las vidas, el daño y la meta.
estadoSiguiente :: Jugador -> Bool -> Bool -> EstadoJuego
estadoSiguiente j recibioDano tocaMeta
    | vidas j <= 0 = GameOver
    | recibioDano = PierdeVida
    | tocaMeta = NivelCompletado
    | otherwise = Jugando

--Tarea 4
gravedad :: Float
gravedad = -400

aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j =
    let (vx, vy) = velJugador j
    in j { velJugador = (vx, vy + realToFrac (gravedad * dt)) }

estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j =
    let (x, y, ancho, _) = boundingBox j
        franja = (x, y - 2, ancho, 2)
    in any (\(Plataforma caja) -> solapan franja caja) ps

moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps =
    let (vx, _) = velJugador j
        jX = resolverEjeX dt j ps
        jY = resolverEjeY dt jX ps
        fase = actualizarFase jY
        direccion
            | vx > 0 = True
            | vx < 0 = False
            | otherwise = mirandoDcha j
    in jY { faseAnim = fase, mirandoDcha = direccion }


resolverEjeX :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeX dt j ps =
    let (x, y) = posJugador j
        (vx, vy) = velJugador j
        xNuevo = x + vx * realToFrac dt
        candidato = j { posJugador = (xNuevo, y) }
        colisiones =
            [ caja | Plataforma caja <- ps
                   , solapan (boundingBox candidato) caja ]
    in case colisiones of
        [] -> candidato
        ((xP, _, anchoP, _):_) ->
            let (_, _, anchoJ, _) = boundingBox j
                xFinal
                    | vx > 0 = xP - anchoJ / 2
                    | vx < 0 = xP + anchoP + anchoJ / 2
                    | otherwise = xNuevo
            in j { posJugador = (xFinal, y)
                 , velJugador = (0, vy) }


resolverEjeY :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeY dt j ps =
    let (x, y) = posJugador j
        (vx, vy) = velJugador j
        yNuevo = y + vy * realToFrac dt
        candidato = j { posJugador = (x, yNuevo) }
        colisiones =
            [ caja | Plataforma caja <- ps
                   , solapan (boundingBox candidato) caja ]
    in case colisiones of
        [] -> candidato
        ((_, yP, _, altoP):_) ->
            let (_, _, _, altoJ) = boundingBox j
                yFinal
                    | vy <= 0 = yP + altoP + altoJ / 2
                    | otherwise = yP - altoJ / 2
            in j { posJugador = (x, yFinal)
                 , velJugador = (vx, 0) }

actualizarFase :: Jugador -> Float
actualizarFase j
    | vy > 1 && faseAnim j < 2 = faseAnim j + 0.1
    | vy < 0 && faseAnim j < 5 = faseAnim j + 0.1
    | agachado j = faseAnim j
    | vx /= 0 = faseAnim j + 0.2
    | otherwise = faseAnim j
  where
    (vx, vy) = velJugador j

resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
    | snd (posJugador j) < -1000 =
        (j { vidas = max 0 (vidas j - 1)
           , velJugador = (0, 0) }, True)
    | otherwise = (j, False)

tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta j metas = any (colisionaCon j) metas

correr :: Float -> Jugador -> Jugador
correr vx j =
    let (_, vy) = velJugador j
    in j { velJugador = (realToFrac vx, vy)
         , agachado = False }

pararX :: Jugador -> Jugador
pararX j =
    let (_, vy) = velJugador j
    in j { velJugador = (0, vy) }

saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
    | estaEnSuelo ps j =
        let (vx, _) = velJugador j
        in j { velJugador = (vx, 300)
             , faseAnim = 0
             , agachado = False }
    | otherwise = j

agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
    | estaEnSuelo ps j =
        j { velJugador = (0, 0)
          , agachado = True }
    | otherwise = j

levantar :: Jugador -> Jugador
levantar j =
    j { agachado = False
      , faseAnim = 0 }

vivo :: Enemigo -> Bool
vivo e = not (puedeMorir e) || tiempoMuerte e == Nothing

enemigosVivos :: Map.Map Int Enemigo -> Map.Map Int Enemigo
enemigosVivos = Map.filter vivo

resolverColisionEnemigos :: Float -> Jugador -> Map.Map Int Enemigo -> (Jugador, Map.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es =
    case [ (k, e) | (k, e) <- Map.toAscList es
                  , vivo e
                  , colisionaCon j e ] of

        [] -> (j, es, False)

        ((k, e):_) ->
            case ladoColision (boundingBox j) (boundingBox e) of
                Arriba | puedeMorir e ->
                    let (vx, _) = velJugador j
                        jNuevo = sumarPuntos 100
                            (j { velJugador = (vx, 200) })
                        esNuevo = Map.adjust
                            (\enemigo -> enemigo { tiempoMuerte = Just t })
                            k es
                    in (jNuevo, esNuevo, False)
                _ ->
                    let (xJ, _) = posJugador j
                        (xE, _) = posEnemigo e
                        dx = xJ - xE
                        jNuevo = perderVida j
                        jFinal = jNuevo
                            { velJugador = (signum dx * 150, 100) }
                    in (jFinal, es, True)


-- Decide qué animación corresponde al estado del jugador.
elegirAccion :: Jugador -> Accion
elegirAccion j
    | vy > 1             = SaltarSubiendo
    | vy < 0             = SaltarCayendo
    | agachado j         = Agachar
    | vx == 0            = Parado
    | otherwise          = Caminar
  where
    (vx, vy) = velJugador j
