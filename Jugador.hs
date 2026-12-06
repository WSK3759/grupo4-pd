
module Jugador
    ( Jugador
    , posJugador, velJugador, vidas, puntuacion
    , faseAnim, mirandoDcha, agachado
    , crearJugador, perderVida, sumarPuntos
    , conVelocidad, moverJugador, estadoSiguiente
    , reaparecer, mover
    , gravedad
    , elegirAccion, dimensionesJugador
    , aplicarGravedad, estaEnSuelo
    , moverYResolver, resolverCaida, tocaMeta
    , correr, pararX, saltar, agachar, levantar
    , resolverColisionEnemigos
    ) where


import Tipos
import Objeto 
import Data.List
import qualified Data.Map as M

------------------------------------------------
-- Bloque 1 - Definicion de tipos (3.0 puntos)
------------------------------------------------

-- SUBTAREA 2 - Registros: jugador, enemigos y estado del juego

-- Representa un jugador con su posicion, velocidad, vidas, y puntuacion por sintaxis de registro
-- TAREA 4 - Ahora también representa al jugador, su estado de movimiento y animación.
data Jugador = Jugador
    { posJugador :: Vector2D
    , velJugador :: Vector2D
    , vidas      :: Int
    , puntuacion :: Int
    , faseAnim   :: Float
    , mirandoDcha :: Bool
    , agachado   :: Bool
    } deriving (Eq, Show)

-- crearJugador
-- Crea un jugador en la posicion indicada, con velocidad cero,
-- las vidas y puntuación indicadas por parámetros (modificación TAREA 4)
crearJugador :: Vector2D -> Int -> Int -> Jugador
crearJugador pos v p = Jugador
    { posJugador = pos
    , velJugador = (0,0)
    , vidas = v
    , puntuacion = p
    , faseAnim = 0
    , mirandoDcha = True
    , agachado = False
    }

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
estadoSiguiente j recibioDano llegaMeta -- modificación: tocaMeta por llegaMeta
    | vidas j <= 0 = GameOver
    | recibioDano = PierdeVida
    | llegaMeta = NivelCompletado
    | otherwise = Jugando


-- SUBTAREA 3 - Instancia Objeto para Jugador

-- La posicion del objeto es la posicion del jugador.
-- Su caja de colision tiene un ancho de 60 y alto de 90
instance Objeto Jugador where
    posicion = posJugador

    boundingBox j = (x - w/2,y - h/2, w, h)
        where
            (x,y) = posJugador j
            (w,h) = dimensionesJugador (elegirAccion j)

-- TAREA 4 - BQ3 - SUBATEAREA 6: 
-- Funciones auxiliares que se incluyen en el enunciado de la Tarea 4
-- Func Auxiliar: reaparecer -> Recoloca al jugador y reinicia su velocidad
reaparecer :: Vector2D -> Jugador -> Jugador
reaparecer pos j = j
    { posJugador = pos, 
      velJugador = (0,0)
    }

-- Func Auxiliar: mover -> Desplaza al jugador una distancia en cada eje
mover :: Float -> Float -> Jugador -> Jugador
mover dx dy j = j { 
    posJugador = sumaVectores (posJugador j) (dx,dy)
    }

-- Constante gravedad = -400 -> Para función `aplicarGravedad`
gravedad :: Float
gravedad = -400

-- 1. aplicarGravedad -> Dada una constante y un jugador, actualiza su velocidad vertical aplicando la constante de gravedad
aplicarGravedad :: Float -> Jugador -> Jugador -- vy := vy + gravedad * dt
aplicarGravedad dt j = conVelocidad (vx, vy + gravedad * dt) j
    where
        (vx, vy) = velJugador j

-- 2. estaEnSuelo -> dada una lista de Plataformas y un jugador, comprueba si hay una plataforma justo debajo del jugador
estaEnSuelo :: [Plataforma] -> Jugador -> Bool
estaEnSuelo ps j =
    any (solapan franja . boundingBox) ps
    where
        (x,y,w,_) = boundingBox j
        franja = (x,y-2,w,2) 

-- 3. correr -> Dada una constante (dt) y un jugador, establece la velocidad horizontal del jugador
-- velocidad horizontal; deja de estar agachado
correr :: Float -> Jugador -> Jugador
correr v j = j { velJugador = (v,vy), agachado = False }
    where
        (_,vy) = velJugador j

-- 4. pararX -> Dado un jugador, detiene su movimiento horizontal
-- velocidad horizontal = 0
pararX :: Jugador -> Jugador
pararX j = conVelocidad (0,vy) j
    where
        (_,vy) = velJugador j

-- 5. saltar -> Dada una lista de Plataformas y un jugador, hace saltar al jugador si está apoyado en una plataforma.
saltar :: [Plataforma] -> Jugador -> Jugador
saltar ps j
    | estaEnSuelo ps j = j { velJugador = (vx, 300), faseAnim = 0, agachado = False }
    | otherwise = j
    where
        (vx,_) = velJugador j

-- 6. agachar -> Dada una lista de Plataformas y un jugador, agacha al jugador solo si está en el suelo
agachar :: [Plataforma] -> Jugador -> Jugador
agachar ps j
    | estaEnSuelo ps j = j { velJugador = (0,0), agachado = True }
    | otherwise = j

-- 7. levantar -> Dado un jugador, hace que el jugador deje de estar agachado
levantar :: Jugador -> Jugador
levantar j = j { agachado = False, faseAnim = 0 }

-- 8. moverYResolver -> Dado una constante de desplazamiento, un jugador y una lista de plataformas, mueve al jugador, resuelve colisiones y actualiza su animación
moverYResolver :: Float -> Jugador -> [Plataforma] -> Jugador
moverYResolver dt j ps =
    actualizarAnimacion (jFinal { mirandoDcha = direccion })
    where
        jX = resolverEjeX dt j ps
        jFinal = resolverEjeY dt jX ps
        (vx,_) = velJugador j
        direccion
            | vx > 0 = True
            | vx < 0 = False
            | otherwise = mirandoDcha j


-- Func Axuliar: mueve al jugador en X y resuelve las colisiones laterales
resolverEjeX :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeX dt j ps
    | vx == 0 = j
    | otherwise =
        case find (colisionaCon jMovido) ps of
            Nothing -> jMovido
            Just p  -> jMovido { posJugador = (nuevaX,y), velJugador = (0,vy) }
                where
                    (xp,_,wp,_) = boundingBox p
                    nuevaX
                        | vx > 0 = xp - w/2
                        | otherwise = xp + wp + w/2
    where
        (_,y) = posJugador j
        (vx,vy) = velJugador j

        jMovido = mover (vx*dt) 0 j
        (_,_,w,_) = boundingBox jMovido

-- Func Auxiliar: Mueve al jugador en Y y resuelve las colisiones verticales
resolverEjeY :: Float -> Jugador -> [Plataforma] -> Jugador
resolverEjeY dt j ps =
    case find (colisionaCon jMovido) ps of
        Nothing -> jMovido
        Just p  -> jMovido { posJugador = (x,nuevaY), velJugador = (vx,0) }
            where
                (_,yp,_,hp) = boundingBox p
                nuevaY
                    | vy <= 0 = yp + hp + h/2
                    | otherwise = yp - h/2
    where
        (x,_) = posJugador j
        (vx,vy) = velJugador j

        jMovido = mover 0 (vy*dt) j
        (_,_,_,h) = boundingBox jMovido


-- Func Auxiliar: Actualiza la fase de animación según la acción del jugador
actualizarAnimacion :: Jugador -> Jugador
actualizarAnimacion j = j { faseAnim = nuevaFase }
    where
        fase = faseAnim j
        nuevaFase
            | elegirAccion j == SaltarSubiendo && fase < 2 = fase + 0.1
            | elegirAccion j == SaltarCayendo && fase < 5 = fase + 0.1
            | elegirAccion j == Caminar = fase + 0.2
            | otherwise = fase

-- 9. resolverCaida -> Dado un jugador, detecta si el jugador ha caído al vacío y resta una vida
resolverCaida :: Jugador -> (Jugador, Bool)
resolverCaida j
    | y < -1000 = (perderVida j, True)
    | otherwise = (j, False)
    where
        (_,y) = posJugador j

-- 10. tocaMeta -> Dado un jugador y una lista de celdas META, comprueba si el jugador colisiona con alguna meta
tocaMeta :: Jugador -> [Meta] -> Bool
tocaMeta = colisionaConAlguno

-- TAREA 4 - BQ3 - SUBTAREA 7
-- 4. resolverColisionEnemigos -> Resuelve la colisión del jugador con el primer enemigo vivo
resolverColisionEnemigos :: Float -> Jugador -> M.Map Int Enemigo -> (Jugador, M.Map Int Enemigo, Bool)
resolverColisionEnemigos t j es =
    case M.lookupMin enemigosColision of
        Nothing -> (j, es, False)
        Just (clave,e)
            | ladoColision (boundingBox j) (boundingBox e) == Arriba && puedeMorir e -> ( conVelocidad (vx,200) (sumarPuntos 100 j), M.adjust (\e' -> e' { tiempoMuerte = Just t }) clave es, False )
            | otherwise -> ( conVelocidad (signum dx * 150,100) (perderVida j), es, True)
            where
                dx = fst (posJugador j) - fst (posEnemigo e)
    where
        (vx,_) = velJugador j
        enemigosColision = M.filter (colisionaCon j) (enemigosVivos es)


-- BQ4 - SUBTAREA 9: Sprites
-- elegirAccion -> Determina la acción actual del jugador según su estado.
elegirAccion :: Jugador -> Accion
elegirAccion j
    | vy > 1    = SaltarSubiendo
    | vy < 0    = SaltarCayendo
    | agachado j = Agachar
    | vx == 0   = Parado
    | otherwise = Caminar
    where
        (vx,vy) = velJugador j

-- dimensionesJugador -> Devuelve las dimensiones del jugador según su acción.
dimensionesJugador :: Accion -> Vector2D
dimensionesJugador Caminar = (60,90)
dimensionesJugador Parado  = (60,90)
dimensionesJugador _       = (40,90)


