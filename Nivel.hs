module Nivel
    ( ErrorNivel(..), NivelData(..), DatosEnemigo(..)
    , buscarClave, splitOn
    , parsearEnemigo, parsearFichero, validarNivel, parsearNivelCompleto
    , gridAPlataformas, metasDesdeMatriz, enemigosDesdeMatriz
    , parsearNiveles, todasLasPosiciones
    ) where

import Data.Array (assocs, elems)
import Data.List (stripPrefix, dropWhileEnd)
import Data.Maybe (maybeToList)
import qualified Data.Map as Map
import Text.Read (readMaybe)

import Tipos
import Matriz
import Objeto (Plataforma(..), Meta(..), Enemigo(..))

------------------------------------------------
-- Bloque 2 - Matrices y estructuras de nivel (2.7 puntos)
------------------------------------------------

-- Funciones auxiliares de la Tarea 3 (sin cambios)

-- buscarClave
-- Busca una clave en una lista de lineas y devuelve el texto
-- que aparece despues de ella en la primera linea que coincida.
-- Si no encuentra la clave, devuelve Nothing.
buscarClave :: String -> [String] -> Maybe String
buscarClave _ [] = Nothing
buscarClave clave (x:xs) =
    case stripPrefix clave x of
        Just valor -> Just valor
        Nothing -> buscarClave clave xs

-- splitOn
-- Divide una cadena en partes usando un caracter separador.
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, [])   -> [a]
    (a, _:b)  -> a : splitOn c b


-- SUBTAREA 5 - Del fichero de nivel a los objetos del mundo (1.5 puntos)

-- Representa los posibles errores al interpretar un nivel.
data ErrorNivel = FormatoInvalido String
                | NivelSinMeta
                | NivelConVariasMetas Int
                | EnemigoDesconocido String
                | ErrorFichero String
                deriving (Eq, Show)

-- Datos de un tipo de enemigo, tal como se declara en la cabecera del nivel.
data DatosEnemigo = DatosEnemigo
    { idDatos      :: String
    , tipoSprite   :: String
    , periodoDatos :: Int
    , mortal       :: Bool
    , tamEnemigo   :: Vector2
    , offsetCaja   :: BoundingBox
    , patronDatos  :: [Vector2]
    }
    deriving (Eq, Show)

-- Representa los datos de un nivel: nombre, fondos, mapa como matriz,
-- desplazamiento de la meta y enemigos declarados.
data NivelData = NivelData
    { nombreNivel  :: String
    , fondos       :: [Int]
    , matrizNivel  :: Matriz
    , metaOffset   :: Vector2
    , enemigosData :: Map.Map String DatosEnemigo
    , tiposEnemigo :: [String]
    }
    deriving (Eq, Show)


-- esEspacio (auxiliar, no exportada)
-- Indica si un caracter es un espacio en blanco (espacio, tabulador o retorno).
esEspacio :: Char -> Bool
esEspacio c = c `elem` " \t\r"

-- recorta (auxiliar, no exportada)
-- Quita los espacios en blanco del principio y del final de un texto.
recorta :: String -> String
recorta = dropWhileEnd esEspacio . dropWhile esEspacio

-- palabra (auxiliar, no exportada)
-- Separa la primera palabra del texto (saltando espacios iniciales) y el resto.
-- Nothing si no queda ninguna palabra.
palabra :: String -> Maybe (String, String)
palabra s = case break esEspacio (dropWhile esEspacio s) of
    ([], _)    -> Nothing
    (p, resto) -> Just (p, resto)

-- grupo (auxiliar, no exportada)
-- Extrae el grupo que empieza en el delimitador de apertura (tras espacios)
-- y acaba en el primer delimitador de cierre, con los delimitadores incluidos,
-- y devuelve ademas el resto del texto. El grupo no admite anidamiento
-- del mismo delimitador, que es lo que ocurre en las tuplas y listas del enemigo.
grupo :: Char -> Char -> String -> Maybe (String, String)
grupo ab ce s = case dropWhile esEspacio s of
    (c:cs) | c == ab -> case break (== ce) cs of
                (dentro, _:resto) -> Just (ab : dentro ++ [ce], resto)
                (_, [])           -> Nothing
    _ -> Nothing

-- parsearEnemigo
-- Interpreta el texto que sigue a "ENEMIGO n:" con el formato
-- id tipo periodo mortal (ancho,alto) (ox,oy,ow,oh) [(vx,vy),...]
-- Nothing si algun campo no se puede leer o sobra texto al final.
parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo texto = do
    (ident, r1)    <- palabra texto
    (tipo, r2)     <- palabra r1
    (periodoT, r3) <- palabra r2
    (mortalT, r4)  <- palabra r3
    periodo        <- readMaybe periodoT
    esMortal       <- readMaybe mortalT
    (tamT, r5)     <- grupo '(' ')' r4
    (offT, r6)     <- grupo '(' ')' r5
    (patT, r7)     <- grupo '[' ']' r6
    tam            <- readMaybe tamT
    caja           <- readMaybe offT
    patron         <- readMaybe patT
    if all esEspacio r7
        then Just (DatosEnemigo ident tipo periodo esMortal tam caja patron)
        else Nothing

-- leerEnemigos (auxiliar, no exportada)
-- Lee las lineas "ENEMIGO k:" consecutivas a partir de k, hasta que falte una.
-- Si alguna esta mal formada, devuelve el error con su numero.
leerEnemigos :: [String] -> Int -> Either ErrorNivel [DatosEnemigo]
leerEnemigos cabecera k =
    case buscarClave ("ENEMIGO " ++ show k ++ ":") cabecera of
        Nothing    -> Right []
        Just texto -> case parsearEnemigo texto of
            Nothing -> Left (FormatoInvalido ("ENEMIGO " ++ show k ++ " mal formado"))
            Just d  -> do
                resto <- leerEnemigos cabecera (k + 1)
                return (d : resto)

-- parsearFichero
-- Interpreta las lineas de un nivel (cabecera ampliada, '---' y mapa)
-- y devuelve sus datos. Si falta algun elemento o hay datos invalidos,
-- devuelve el error. Se ignoran los retornos de carro ('\r') y las
-- lineas en blanco al final del mapa.
parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineasBrutas = do

    let lineas = map (filter (/= '\r')) lineasBrutas

    -- Separamos la cabecera y el mapa buscando "---"
    (cabecera, mapa) <-
        case break ((== "---") . recorta) lineas of
            (_, []) -> Left (FormatoInvalido "falta el separador '---'")
            (cab, _:filas)
                | null (sinBlancas filas) -> Left (FormatoInvalido "falta el mapa")
                | otherwise               -> Right (cab, sinBlancas filas)

    -- Buscamos el nombre del nivel
    nombre <-
        case buscarClave "NOMBRE: " cabecera of
            Nothing -> Left (FormatoInvalido "falta la clave 'NOMBRE: '")
            Just n  -> Right n

    -- Buscamos los fondos del nivel
    fondosTexto <-
        case buscarClave "FONDOS: " cabecera of
            Nothing -> Left (FormatoInvalido "falta la clave 'FONDOS: '")
            Just f  -> Right f

    -- Separamos los fondos y los convertimos a numeros
    listaFondos <-
        case mapM readMaybe (splitOn ',' fondosTexto) of
            Nothing -> Left (FormatoInvalido "FONDOS no numerico")
            Just fs -> Right fs

    -- Buscamos el desplazamiento de la meta
    offsetTexto <-
        case buscarClave "META OFFSET:" cabecera of
            Nothing -> Left (FormatoInvalido "falta la clave 'META OFFSET:'")
            Just o  -> Right o

    -- Debe ser exactamente un par de numeros: x,y
    offset <-
        case mapM readMaybe (splitOn ',' offsetTexto) of
            Just [x, y] -> Right (x, y)
            _           -> Left (FormatoInvalido "META OFFSET no valido")

    -- Buscamos los tipos de enemigo (la lista puede estar vacia)
    tiposTexto <-
        case buscarClave "TIPOS DE ENEMIGO:" cabecera of
            Nothing -> Left (FormatoInvalido "falta la clave 'TIPOS DE ENEMIGO:'")
            Just t  -> Right t

    let tipos = filter (not . null) (map recorta (splitOn ',' tiposTexto))

    -- Leemos los enemigos declarados
    datos <- leerEnemigos cabecera 1

    -- Construimos el nivel con los datos obtenidos
    return NivelData
        { nombreNivel  = nombre
        , fondos       = listaFondos
        , matrizNivel  = gridAMatriz (parsearGrid mapa)
        , metaOffset   = offset
        , enemigosData = Map.fromList [(idDatos d, d) | d <- datos]
        , tiposEnemigo = tipos
        }
    where
        -- Quita las lineas en blanco del final del mapa.
        sinBlancas = dropWhileEnd (all esEspacio)


-- validarNivel
-- Comprueba que un nivel tenga exactamente una meta y que todos los
-- enemigos del mapa esten declarados en la cabecera. Se comprueba
-- primero la meta.
validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nivel
    | numeroMetas == 0 = Left NivelSinMeta
    | numeroMetas > 1  = Left (NivelConVariasMetas numeroMetas)
    | otherwise        = case desconocidos of
        (ident:_) -> Left (EnemigoDesconocido ident)
        []        -> Right nivel
    where
        m            = matrizNivel nivel
        numeroMetas  = length (posicionesDe esMeta m)
        desconocidos = [ ident
                       | InicioEnemigo ident <- elems m
                       , not (Map.member ident (enemigosData nivel)) ]


-- parsearNivelCompleto
-- Primero interpreta los datos del fichero y despues valida el nivel.
-- Si alguna funcion devuelve un error, se conserva ese error.
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas =
    parsearFichero lineas >>= validarNivel


-- gridAPlataformas
-- Una plataforma del tamano de una baldosa por cada celda solida.
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m =
    [ Plataforma (x, y, anchoBaldosa, altoBaldosa)
    | p <- posicionesDe esSolido m
    , let (x, y) = posicionMundo m p ]

-- metasDesdeMatriz
-- Una meta por cada celda META. Su posicion es la de la celda, desplazada
-- media baldosa a la derecha mas el desplazamiento (xo, yo) del nivel.
metasDesdeMatriz :: Vector2 -> Matriz -> [Meta]
metasDesdeMatriz (xo, yo) m =
    [ Meta (x + anchoBaldosa / 2 + xo, y + yo)
    | p <- posicionesDe esMeta m
    , let (x, y) = posicionMundo m p ]

-- crearEnemigo (auxiliar, no exportada)
-- Enemigo a partir de sus datos y de la esquina inferior izquierda de su celda.
-- Se centra en la celda en horizontal y se apoya en el suelo de la celda
-- (su centro queda a media altura de su sprite). Su velocidad inicial es la
-- primera del patron, o (0,0) si el patron esta vacio.
crearEnemigo :: DatosEnemigo -> Vector2 -> Enemigo
crearEnemigo d (x, y) = Enemigo
    { idEnemigo   = idDatos d
    , posEnemigo  = (x + anchoBaldosa / 2, y + alto / 2)
    , velEnemigo  = primera (patronDatos d)
    , dimEnemigo  = tamEnemigo d
    , hitOffset   = offsetCaja d
    , patronMov   = patronDatos d
    , periodoMov  = periodoDatos d
    , contador    = 0
    , indicePatron = 0
    , tiempoMuerte = Nothing
    , puedeMorir  = mortal d
    }
    where
        (_, alto) = tamEnemigo d
        primera []    = (0, 0)
        primera (v:_) = v

-- enemigosDesdeMatriz
-- Un enemigo por cada celda InicioEnemigo cuyo id este en los datos,
-- numerados desde 0 en el orden del mapa (por filas). Los ids que no
-- estan declarados se ignoran sin fallar.
enemigosDesdeMatriz :: Map.Map String DatosEnemigo -> Matriz -> Map.Map Int Enemigo
enemigosDesdeMatriz datos m = Map.fromList (zip [0 ..] enemigos)
    where
        enemigos = [ crearEnemigo d (posicionMundo m p)
                   | (p, InicioEnemigo ident) <- assocs m
                   , d <- maybeToList (Map.lookup ident datos) ]


------------------------------------------------
-- BONUS - Functor, Applicative y Traversable
------------------------------------------------

-- BONUS 3 - parsearNiveles (0.25 puntos)
-- Interpreta y valida una lista de niveles.
-- Devuelve todos los niveles validos o el primer error.
-- Utilizamos traverse con Either.
parsearNiveles :: [[String]] -> Either ErrorNivel [NivelData]
parsearNiveles = traverse parsearNivelCompleto


-- BONUS 4 - todasLasPosiciones (0.25 puntos)
-- Devuelve todas las posiciones (fila, columna) de un Grid.
-- Utilizamos el Applicative de listas y no comprensiones.
todasLasPosiciones :: Grid -> [(Int, Int)]
todasLasPosiciones [] = []
todasLasPosiciones g@(fila:_) =
    (,) <$> [0 .. length g - 1] <*> [0 .. length fila - 1]