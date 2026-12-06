
module Jugador
    ( Jugador
    , posJugador, velJugador, vidas, puntuacion
    , faseAnim, mirandoDcha, agachado
    , crearJugador, reaparecer, mover
    , perderVida, sumarPuntos
    , conVelocidad, moverJugador, estadoSiguiente
    , gravedad, aplicarGravedad
    , estaEnSuelo, moverYResolver
    , elegirAccion
    , resolverCaida, tocaMeta
    , correr, pararX, saltar, agachar, levantar
    , resolverColisionEnemigos
    ) where


import Tipos
import Objeto (Objeto(..), Plataforma, Meta, Enemigo(..),
               solapan, colisionaCon, ladoColision,
               LadoColision(..), enemigosVivos)

import qualified Data.Map as M
import Sprites (Accion(..))

-- ---------------------------------------------------------------------
-- BLOQUE 3 - FISICA Y ENEMIGOS (1.5 puntos)
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 6 - EL JUGADOR Y LA FISICA (0.75 puntos)
-- ---------------------------------------------------------------------

-- Representa al jugador con su posicion, velocidad, vidas,
-- puntuacion y estado de animacion.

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
-- Crea un jugador en reposo, mirando a la derecha y sin agachar.

crearJugador :: Vector2 -> Int -> Int -> Jugador
crearJugador pos v p = Jugador pos (0,0) v p 0 True False


-- reaparecer
-- Cambia la posicion del jugador y pone su velocidad a cero.
reaparecer :: Vector2 -> Jugador -> Jugador
reaparecer pos j = j
    { posJugador = pos
    , velJugador = (0,0)
    }

-- mover
-- Desplaza al jugador una cantidad en horizontal y vertical.
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j = j
    { posJugador = sumaVectores (posJugador j) (dx,dy)
    }

-- Constante de gravedad del juego.

gravedad :: Float
gravedad = -400

-- Funcion: aplicarGravedad
-- Actualiza la velocidad vertical del jugador segun la gravedad.

aplicarGravedad :: Float -> Jugador -> Jugador
aplicarGravedad dt j = j
    { velJugador = (vx, vy + gravedad * dt)
    }
    where
        (vx,vy) = velJugador j


-- Funcion: estaEnSuelo
-- Comprueba si hay alguna plataforma justo debajo del jugador.

estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo plataformas j =
    or [solapan franja (boundingBox p) | p <- plataformas]
    where
        (x,y,w,_) = boundingBox j
        franja = (x, y-2, w, 2)


-- Funcion: moverYResolver
-- Mueve al jugador en los dos ejes y actualiza su animacion.

moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps = j2
    { faseAnim = nuevaFase
    , mirandoDcha = nuevaDireccion
    }
    where
        (vxInicial,_) = velJugador j
        j1 = resolverEjeX dt j ps
        j2 = resolverEjeY dt j1 ps

        (vx,vy) = velJugador j2
        fase = faseAnim j2

        nuevaDireccion
            | vxInicial > 0 = True
            | vxInicial < 0 = False
            | otherwise = mirandoDcha j

        nuevaFase
            | vy > 1 && fase < 2 = fase + 0.1
            | vy < 0 && fase < 5 = fase + 0.1
            | not (agachado j2) && vx /= 0 && vy >= 0 && vy <= 1 =
                fase + 0.2
            | otherwise = fase


-- Auxiliar: resolverEjeX
-- Mueve al jugador horizontalmente y evita atravesar plataformas.

resolverEjeX :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeX dt j ps
    | vx == 0 = j
    | otherwise =
        case [p | p <- ps, solapan (boundingBox jMov) (boundingBox p)] of
            [] -> jMov
            (p:_) ->
                let (xp,_,wp,_) = boundingBox p
                    (_,y) = posJugador jMov
                    (_,_,w,_) = boundingBox jMov
                    nuevoX = if vx > 0 then xp - w/2
                             else xp + wp + w/2
                in jMov {posJugador = (nuevoX,y), velJugador = (0,vy)}
    where
        (vx,vy) = velJugador j
        jMov = mover (vx*dt) 0 j


-- auxiliar: resolverEjeY
-- Mueve al jugador verticalmente y resuelve las colisiones.

resolverEjeY :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeY dt j ps =
    case [p | p <- ps, solapan (boundingBox jMov) (boundingBox p)] of
        [] -> jMov
        (p:_) ->
            let (_,yp,_,hp) = boundingBox p
                (x,_) = posJugador jMov
                (_,_,_,h) = boundingBox jMov
                nuevoY = if vy <= 0 then yp + hp + h/2
                         else yp - h/2
            in jMov {posJugador = (x,nuevoY), velJugador = (vx,0)}
    where
        (vx,vy) = velJugador j
        jMov = mover 0 (vy*dt) j


-- Funcion: resolverCaida
-- Si el jugador cae por debajo de -1000, pierde una vida.
-- Devuelve True si se ha caido.

resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
    | y < -1000 = (perderVida j, True)
    | otherwise = (j, False)
    where
        (_,y) = posJugador j


-- Funcion: tocaMeta
-- Comprueba si el jugador colisiona con alguna meta.

tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta j metas = any (colisionaCon j) metas


-- Funcion: correr
-- Cambia la velocidad horizontal del jugador.

correr :: Float -> Jugador -> Jugador
correr vx j = j {velJugador = (vx,vy)}
    where
        (_,vy) = velJugador j


-- Funcion: pararX
-- Detiene el movimiento horizontal del jugador.

pararX :: Jugador -> Jugador
pararX j = correr 0 j


-- Funcion: saltar
-- Permite saltar solo cuando el jugador esta en el suelo.

saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
    | estaEnSuelo ps j = j
        { velJugador = (vx,300)
        , faseAnim = 0
        , agachado = False
        }
    | otherwise = j
    where
        (vx,_) = velJugador j


-- Funcion: agachar
-- Agacha al jugador y lo detiene si esta en el suelo.

agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
    | estaEnSuelo ps j = j
        { velJugador = (0,0)
        , agachado = True
        }
    | otherwise = j


-- Funcion: levantar
-- Hace que el jugador deje de estar agachado.

levantar :: Jugador -> Jugador
levantar j = j
    { agachado = False
    , faseAnim = 0
    }


-- ---------------------------------------------------------------------
-- SUBTAREA 7 - ENEMIGOS (0.75 puntos)
-- ---------------------------------------------------------------------

-- resolverColisionEnemigos
-- Comprueba si el jugador choca con algun enemigo vivo.
-- Segun el tipo de choque, mata al enemigo o pierde una vida.

resolverColisionEnemigos :: Float -> Jugador -> M.Map Int Enemigo
                        -> (Jugador, M.Map Int Enemigo, Bool)

resolverColisionEnemigos t j enemigos =
    case colisiones of
        [] -> (j, enemigos, False)

        ((k,e):_)
            -- Si cae encima y el enemigo puede morir
            | ladoColision (boundingBox j) (boundingBox e) == Arriba
              && puedeMorir e ->
                (sumarPuntos 100 (conVelocidad (vx,200) j),
                 M.adjust (\en -> en {tiempoMuerte = Just t}) k enemigos,
                 False)

            -- Si choca por otro lado o el enemigo no puede morir
            | otherwise ->
                (conVelocidad (signum dx * 150,100) (perderVida j),
                 enemigos,
                 True)
            where
                (vx,_) = velJugador j
                (xj,_) = posJugador j
                (xe,_) = posEnemigo e
                dx = xj - xe

    where
        colisiones =
            [(k,e) | (k,e) <- M.toAscList (enemigosVivos enemigos),
                     colisionaCon j e]

-- perderVida
-- Resta una vida al jugador sin que pueda tener vidas negativas.
perderVida :: Jugador -> Jugador
perderVida j = j 
    { 
        vidas = max 0 (vidas j - 1)  -- contruir un nuevo jugador igual que j pero cambiando el campo vidas
    }

-- sumarPuntos
-- Suma una cantidad de puntos a la puntuacion actual (parecida a perderVida pero actualizando puntuacion)
sumarPuntos :: Int -> Jugador -> Jugador
sumarPuntos n j = j
    { 
        puntuacion = puntuacion j + n 
    }

-- conVelocidad
-- Cambia la velocidad del jugador.
conVelocidad :: Vector2D -> Jugador -> Jugador
conVelocidad v j = j 
    {
        velJugador = v
    }

-- moverJugador
-- Actualiza la posicion del jugador segun su velocidad
-- y el tiempo transcurrido.
moverJugador :: Float -> Jugador -> Jugador
moverJugador dt j = j
    {
        posJugador = sumaVectores (posJugador j) -- sumaVectores calcula nueva posición
        (escalarVector dt (velJugador j)) -- escalaVector calcula el desplazamiento
    }

-- estadoSiguiente
-- Determina el estado del juego segun las vidas,
-- si recibe daño o si llega a la meta.
estadoSiguiente :: Jugador -> Bool -> Bool -> EstadoJuego
estadoSiguiente j recibioDano llegoMeta
    | vidas j <= 0 = GameOver
    | recibioDano = PierdeVida
    | llegoMeta = NivelCompletado
    | otherwise = Jugando


-- SUBTAREA 3 - Instancia Objeto para Jugador

-- La posicion del objeto es la posicion del jugador.
-- Su caja de colision tiene un ancho de 60 y alto de 90
instance Objeto Jugador where
    posicion = posJugador

    -- Calcula la caja de colision centrada en el jugador.
    -- Su tamaño depende de la accion que este realizando.

    boundingBox j = (x-w/2, y-h/2, w, h)
        where
            (x,y) = posJugador j
            (w,h) = dimensionesJugador (elegirAccion j)


-- ---------------------------------------------------------------------
-- BLOQUE 4 - ENTRADA/SALIDA, SPRITES Y BUCLE DE JUEGO
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 9 - SPRITES (0.75 puntos)
-- ---------------------------------------------------------------------

-- Funcion: elegirAccion
-- Devuelve la accion del jugador segun su velocidad y si esta agachado.

-- si el jugador está cayendo y tiene velocidad horizontal, debe mostrarse SaltarCayendo, no Caminar
elegirAccion :: Jugador -> Accion
elegirAccion j
    | vy > 1 = SaltarSubiendo
    | vy < 0 = SaltarCayendo
    | agachado j = Agachar
    | vx == 0 = Parado
    | otherwise = Caminar
    where
        (vx,vy) = velJugador j


-- Funcion auxiliar: dimensionesJugador
-- Devuelve las dimensiones del jugador segun su accion.

dimensionesJugador :: Accion -> Vector2
dimensionesJugador Caminar = (60,90)
dimensionesJugador Parado = (60,90)
dimensionesJugador SaltarSubiendo = (60,90)
dimensionesJugador SaltarCayendo = (60,90)
dimensionesJugador Agachar = (60,90)