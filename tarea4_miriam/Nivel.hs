

module Nivel
    ( ErrorNivel(..), NivelData(..)
    , buscarClave, splitOn
    , parsearFichero, validarNivel, parsearNivelCompleto
    , tamCelda, posicionCelda
    , gridAPlataformas, metasDesdeGrid --, enemigosDesdeGrid
    , enemigosDesdeMatriz
    , metasDesdeMatriz
    , parsearNiveles, todasLasPosiciones
    , DatosEnemigo(..), -- tarea 4
    parsearEnemigo
    ) where

import Data.List (stripPrefix)
import Tipos
import Text.Read (readMaybe)

import Objeto (Plataforma(..), Meta(..), Enemigo(..))

import qualified Data.Map as M
import Matriz (Matriz, gridAMatriz, matrizAGrid, posicionesDe,
               posicionMundo, celdaEn)
------------------------------------------------
-- Bloque 2 - Monadas (3.0 puntos)
------------------------------------------------

-- SUBTAREA 4 - La monada Maybe: partidas guardadas
-- y tabla de puntuaciones (1.25 puntos)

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



-- SUBTAREA 4 - Funcion auxiliar splitOn (como en la tarea 1)
-- Divide una cadena en partes usando un caracter separador.
splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
    (a, [])   -> [a]
    (a, _:b)  -> a : splitOn c b


------------------------------------------------
-- Bloque 2 - Monadas (3.0 puntos)
------------------------------------------------

-- SUBTAREA 5 - La monada Either: interpretar y validar un nivel (1.75 puntos)

-- Representa los posibles errores al interpretar un nivel.
data ErrorNivel = FormatoInvalido String
                | NivelSinMeta
                | NivelConVariasMetas Int
                | EnemigoDesconocido String
                | ErrorFichero String
                deriving (Eq, Show)

-- Representa los datos de un nivel: nombre, fondos y mapa.
data NivelData = NivelData
    { nombreNivel   :: String
    , fondos        :: [Int]
    , matrizNivel   :: Matriz
    , metaOffset    :: Vector2
    , enemigosData  :: M.Map String DatosEnemigo
    , tiposEnemigo  :: [String]
    }
    deriving (Eq, Show)

-- parsearFichero de la tarea 4
-- Lee los datos de la cabecera y el mapa de un nivel.
-- Devuelve un error si algun dato obligatorio no es valido.

parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineas = do

    -- Separamos la cabecera y el mapa.
    (cabecera, mapa) <-
        case break (== "---") lineas of
            (_, []) -> Left (FormatoInvalido "falta el separador '---'")
            (cab, _:filas) -> Right (cab, reverse (dropWhile (null . words) (reverse filas)))

    -- Leemos los datos de la cabecera.
    nombre <- leerCampo "NOMBRE:" cabecera
    textoFondos <- leerCampo "FONDOS:" cabecera
    textoOffset <- leerCampo "META OFFSET:" cabecera
    textoTipos <- leerCampo "TIPOS DE ENEMIGO:" cabecera

    -- Convertimos los fondos a numeros.
    listaFondos <-
        case mapM readMaybe (splitOn ',' textoFondos) of
            Nothing -> Left (FormatoInvalido "FONDOS no valido")
            Just fs -> Right fs

    -- Convertimos el desplazamiento de la meta.
    offset <-
        case readMaybe ("(" ++ textoOffset ++ ")") of
            Nothing -> Left (FormatoInvalido "META OFFSET no valido")
            Just p -> Right p

    -- Leemos los enemigos declarados.
    enemigos <- leerEnemigos 1 cabecera

    let tipos = if null (words textoTipos)
                then []
                else map (unwords . words) (splitOn ',' textoTipos)

    if null mapa
        then Left (FormatoInvalido "falta el mapa")
        else Right (NivelData nombre listaFondos
                    (gridAMatriz (parsearGrid mapa))
                    offset enemigos tipos)


-- Funcion auxiliar: leerCampo
-- Busca una clave de la cabecera y devuelve su contenido.

leerCampo :: String -> [String] -> Either ErrorNivel String
leerCampo clave cabecera =
    case buscarClave clave cabecera of
        Nothing -> Left (FormatoInvalido ("falta " ++ clave))
        Just texto -> Right (dropWhile (== ' ') texto)


-- Funcion auxiliar: leerEnemigos
-- Lee los enemigos consecutivos de la cabecera.

leerEnemigos :: Int -> [String] -> Either ErrorNivel (M.Map String DatosEnemigo)
leerEnemigos n cabecera =
    case buscarClave ("ENEMIGO " ++ show n ++ ":") cabecera of
        Nothing -> Right M.empty
        Just texto -> do
            dato <-
                case parsearEnemigo (dropWhile (== ' ') texto) of
                    Nothing -> Left (FormatoInvalido
                                    ("ENEMIGO " ++ show n ++ " mal formado"))
                    Just d -> Right d

            resto <- leerEnemigos (n+1) cabecera
            Right (M.insert (idDatos dato) dato resto)

-- validarNivel
-- Comprueba que un nivel tenga exactamente una meta.
-- Si no tiene ninguna o tiene varias, devuelve el error correspondiente.

-- Funcion: validarNivel
-- Comprueba que haya una meta y que los enemigos esten declarados.

validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nivel
    | numeroMetas == 0 = Left NivelSinMeta
    | numeroMetas > 1 = Left (NivelConVariasMetas numeroMetas)
    | otherwise =
        case desconocidos of
            (ident:_) -> Left (EnemigoDesconocido ident)
            [] -> Right nivel
    where
        matriz = matrizNivel nivel
        numeroMetas = length (posicionesDe esMeta matriz)

        desconocidos =
            [ident | InicioEnemigo ident <- concat (matrizAGrid matriz),
                     M.notMember ident (enemigosData nivel)]


-- parsearNivelCompleto
-- Primero interpreta los datos del fichero y despues valida el nivel.
-- Si alguna funcion devuelve un error, se conserva ese error.
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas =
    parsearFichero lineas >>= validarNivel


------------------------------------------------
-- Bloque 3 - Gloss: del mapa al mundo jugable
------------------------------------------------

-- SUBTAREA 6A - Del mapa a los objetos (0.75 puntos)

-- Tamaño de cada celda del mapa.
tamCelda :: Float
tamCelda = 40 -- cada celda del mapa mide `tamCelda = 40` unidades.

-- posicionCelda
-- Calcula la posicion de una celda segun su fila y columna.
-- La primera fila del texto es la mas alta del mapa.
posicionCelda :: Int -> Int -> Int -> Vector2D -- Dado un numero total de filas en un mapa, una fila i una columna j, calcula la posicion de la celda que se encuentra en esa posicion (i, j)
posicionCelda total i j = (realToFrac x, realToFrac y)
    where
        (x, y) = (fromIntegral j * tamCelda, fromIntegral (total-1-i) * tamCelda)



-- gridAPlataformas -- subtarea 5
-- Recorre el mapa y crea una plataforma por cada celda solida.
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m =
    [Plataforma (x, y, anchoBaldosa, altoBaldosa)
    | p <- posicionesDe esSolido m
    , let (x,y) = posicionMundo m p]


-- Funcion: metasDesdeMatriz
-- Crea una meta por cada celda META, aplicando el desplazamiento indicado.

metasDesdeMatriz :: Vector2 -> Matriz -> [Meta]
metasDesdeMatriz (xo,yo) m =
    [Meta (x + anchoBaldosa/2 + xo, y + yo)
    | p <- posicionesDe esMeta m
    , let (x,y) = posicionMundo m p]

-- metasDesdeGrid
-- Recorre el mapa y crea una Meta en cada celda META.
metasDesdeGrid :: Grid -> [Meta] -- Dado un nivel, devuelve la posicion de las celdas Metas de ese nivel
metasDesdeGrid grd = [Meta {posMeta = posM} | (i, fila) <- zip [0..] grd, 
            (j, celda) <- zip [0..] fila, 
            esMeta celda, 
            let posM = posicionCelda (length grd) i j]


-- enemigosDesdeGrid
-- Crea un enemigo por cada InicioEnemigo del mapa.
-- Los enemigos se colocan en el centro de su celda.
-- enemigosDesdeGrid :: Grid -> [Enemigo] -- dado un nivel, devuelve los enemigos de ese nivel con la posicion de la celda en la que se encuentran
-- enemigosDesdeGrid grd =
--     [ Enemigo
--         { idEnemigo = ident
--         , posEnemigo = (x + tamCelda/2, y + tamCelda/2)
--         , velEnemigo = (-40, 0)
--         , tamEnemigo = (tamCelda, tamCelda)
--         , tipoEnemigo = Patrulla
--         }
--     | (i, fila) <- zip [0..] grd
--     , (j, InicioEnemigo ident) <- zip [0..] fila
--     , let (x,y) = posicionCelda (length grd) i j
--     ]

-- Funcion: enemigosDesdeMatriz
-- Crea los enemigos del nivel a partir de sus posiciones y datos.
-- Los numera desde 0 e ignora los identificadores desconocidos.

enemigosDesdeMatriz :: M.Map String DatosEnemigo -> Matriz -> M.Map Int Enemigo
enemigosDesdeMatriz datos m = M.fromList (zip [0..] enemigos)
    where
        enemigos =
            [Enemigo
                { idEnemigo = ident
                , posEnemigo = (x + anchoBaldosa/2, y + alto/2)
                , velEnemigo = velocidad
                , dimEnemigo = tamEnemigo d
                , hitOffset = offsetCaja d
                , patronMov = patronDatos d
                , periodoMov = periodoDatos d
                , contador = 0
                , indicePatron = 0
                , tiempoMuerte = Nothing
                , puedeMorir = mortal d
                }
            | p <- posicionesDe esEnemigo m
            , Just (InicioEnemigo ident) <- [celdaEn m p]
            , Just d <- [M.lookup ident datos]
            , let (x,y) = posicionMundo m p
            , let (_,alto) = tamEnemigo d
            , let velocidad = case patronDatos d of
                                  [] -> (0,0)
                                  (v:_) -> v
            ]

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
todasLasPosiciones (fila:filas) =
    (,) <$> [0 .. length filas] <*> [0 .. length fila - 1]


-- ---------------------------------------------------------------------
-- BLOQUE 2 - MATRICES Y ESTRUCTURAS DE NIVEL (2.7 puntos)
-- ---------------------------------------------------------------------

-- ---------------------------------------------------------------------
-- SUBTAREA 5 - DEL FICHERO DE NIVEL A LOS OBJETOS DEL MUNDO (1.5 puntos)
-- ---------------------------------------------------------------------

-- Guarda los datos de un tipo de enemigo leidos del fichero.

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


-- Funcion: parsearEnemigo
-- Lee los datos de un enemigo.
-- Si algun dato es incorrecto, devuelve Nothing.

parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo texto =
    case words texto of
        (ident:tipo:per:mort:resto) -> do
            periodo <- readMaybe per
            esMortal <- readMaybe mort

            (textoTam, resto1) <- extraerTupla (unwords resto)
            tam <- readMaybe textoTam

            (textoCaja, resto2) <- extraerTupla resto1
            caja <- readMaybe textoCaja

            patron <- readMaybe resto2

            if length ident == 1
                then Just (DatosEnemigo ident tipo periodo esMortal
                                       tam caja patron)
                else Nothing
        _ -> Nothing


-- Funcion auxiliar: extraerTupla
-- Separa una tupla del resto del texto, aunque tenga espacios.

extraerTupla :: String -> Maybe (String, String)
extraerTupla ('(':xs) =
    case break (== ')') xs of
        (contenido, ')':resto) ->
            Just ("(" ++ contenido ++ ")", dropWhile (== ' ') resto)
        _ -> Nothing
extraerTupla _ = Nothing
