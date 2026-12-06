
module Nivel
    ( ErrorNivel(..), NivelData(..)
    , DatosEnemigo(..)
    , buscarClave, splitOn
    , parsearFichero, validarNivel, parsearNivelCompleto
    , parsearNiveles, todasLasPosiciones
    , parsearEnemigo
    , gridAPlataformas
    , metasDesdeMatriz
    , enemigosDesdeMatriz
    ) where


import Data.List (stripPrefix)

import Objeto (Plataforma(..), Meta(..), Enemigo(..))

import qualified Data.Map as M
import Data.Array
import Text.Read (readMaybe)
import Tipos 
import Matriz 

-- TAREA 4 - BQ2 - SUBTAREA 5: Del fichero de nivel a los objetos del mundo
-- Cabecera del nivel ampliada con DatosEnemigo, NivelData y ErrorNivel
data DatosEnemigo = DatosEnemigo
    { idDatos      :: String,
      tipoSprite   :: String,
      periodoDatos :: Int,
      mortal       :: Bool,
      tamEnemigo   :: Vector2D,
      offSetCaja   :: BoundingBox,
      patronDatos  :: [Vector2D]
    } deriving (Eq, Show)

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

-- Representa los posibles errores al interpretar un nivel
data ErrorNivel = FormatoInvalido String
                | NivelSinMeta
                | NivelConVariasMetas Int
                | EnemigoDesconocido String
                | ErrorFichero String
                deriving (Eq, Show)

-- Representa los datos de un nivel: nombre, fondos y mapa
data NivelData = NivelData
    { nombreNivel :: String
    , fondos      :: [Int]
    , matrizNivel :: Matriz
    , metaOffset  :: Vector2D
    , enemigosData :: M.Map String DatosEnemigo
    , tiposEnemigo :: [String]
    } deriving (Eq, Show)


-- parsearFichero
-- Interpreta las lineas de un nivel y devuelve sus datos.
-- Si falta algun elemento o hay datos invalidos, devuelve el error.
{-
parsearFichero :: [String] -> Either ErrorNivel NivelData
parsearFichero lineas = do

    -- Separamos la cabecera y el mapa buscando "---"
    (cabecera, mapa) <-
        case break (== "---") lineas of
            (_, []) -> Left (FormatoInvalido "falta el separador '---'")
            (cab, _:filas)
                | null filas -> Left (FormatoInvalido "falta el mapa")
                | otherwise -> Right (cab, filas)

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

    -- Construimos el nivel con los datos obtenidos
    return (NivelData nombre listaFondos (parsearGrid mapa))
-}

-- validarNivel
-- Comprueba que un nivel tenga exactamente una meta.
-- Si no tiene ninguna o tiene varias, devuelve el error correspondiente.
{-
validarNivel :: NivelData -> Either ErrorNivel NivelData
validarNivel nivel
    | numeroMetas == 0 = Left NivelSinMeta
    | numeroMetas > 1  = Left (NivelConVariasMetas numeroMetas)
    | otherwise       = Right nivel
    where
        numeroMetas = length (filter (== META) (concat (gridNivel nivel)))
-}


-- parsearNivelCompleto
-- Primero interpreta los datos del fichero y despues valida el nivel.
-- Si alguna funcion devuelve un error, se conserva ese error.
{-
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData
parsearNivelCompleto lineas =
    parsearFichero lineas >>= validarNivel
-}

------------------------------------------------
-- Bloque 3 - Gloss: del mapa al mundo jugable
------------------------------------------------

-- SUBTAREA 6A - Del mapa a los objetos (0.75 puntos)

-- Tamaño de cada celda del mapa.
-- tamCelda :: Float
-- tamCelda = 40 -- cada celda del mapa mide `tamCelda = 40` unidades.

-- posicionCelda
-- Calcula la posicion de una celda segun su fila y columna.
-- La primera fila del texto es la mas alta del mapa.
{-
posicionCelda :: Int -> Int -> Int -> Vector2D -- Dado un numero total de filas en un mapa, una fila i una columna j, calcula la posicion de la celda que se encuentra en esa posicion (i, j)
posicionCelda total i j = (realToFrac x, realToFrac y)
    where
        (x, y) = (fromIntegral j * tamCelda, fromIntegral (total-1-i) * tamCelda)
-}


-- gridAPlataformas
-- Recorre el mapa y crea una plataforma por cada celda solida.
{-
gridAPlataformas :: Grid -> [Plataforma] -- Dada un nivel (Lista de listas de Celda), devuelve una lista de Plataformas por cada celda Solido encontrada en el nivel
gridAPlataformas grd = [Plataforma (realToFrac x, realToFrac y, tamCelda, tamCelda) | (i, fila) <- zip [0..] grd, 
            (j, celda) <- zip [0..] fila, 
            esSolido celda, 
            let (x,y) = posicionCelda (length grd) i j]
-}

-- metasDesdeGrid
-- Recorre el mapa y crea una Meta en cada celda META.
{-
metasDesdeGrid :: Grid -> [Meta] -- Dado un nivel, devuelve la posicion de las celdas Metas de ese nivel
metasDesdeGrid grd = [Meta {posMeta = posM} | (i, fila) <- zip [0..] grd, 
            (j, celda) <- zip [0..] fila, 
            esMeta celda, 
            let posM = posicionCelda (length grd) i j]
-}

-- enemigosDesdeGrid
-- Crea un enemigo por cada InicioEnemigo del mapa.
-- Los enemigos se colocan en el centro de su celda.
{-
enemigosDesdeGrid :: Grid -> [Enemigo] -- dado un nivel, devuelve los enemigos de ese nivel con la posicion de la celda en la que se encuentran
enemigosDesdeGrid grd =
    [ Enemigo
        { idEnemigo = ident
        , posEnemigo = (x + tamCelda/2, y + tamCelda/2)
        , velEnemigo = (-40, 0)
        , dimEnemigo = (tamCelda, tamCelda)
        , tipoEnemigo = Patrulla
        }
    | (i, fila) <- zip [0..] grd
    , (j, InicioEnemigo ident) <- zip [0..] fila
    , let (x,y) = posicionCelda (length grd) i j
    ]
-}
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


-- TAREA 4 - BQ2 - SUBTAREA 5: Del fichero de nivel a los objetos del mundo

-- Auxiliar de parseo: lee un tipo con Read y devuelve el resto del String
readMaybeConResto :: Read a => String -> Maybe (a, String)
readMaybeConResto str = case reads str of
    [(val, resto)] -> Just (val, resto)
    _             -> Nothing

-- Auxiliar de búsqueda en la cabecera: convertidor auxiliar de Maybe a Either 
maybeToEither :: e -> Maybe a -> Either e a
maybeToEither _ (Just x) = Right x 
maybeToEither e Nothing = Left e

-- 1. parsearEnemigo -> Dado un String devuelve una configuración de enemigo de la cabecera
-- Ejemplo: "1 lawnmower 100 True (100, 90) (0.15, 0, 0.7, 0.5) [(-50, 0), (50, 0)]"
parsearEnemigo :: String -> Maybe DatosEnemigo
parsearEnemigo s = case words s of
    (ident:tipo:period:mortal:resto) -> do
        periodo  <- readMaybe period
        esMortal <- readMaybe mortal
        let restoCadena = unwords resto
        (tam, r1) <- readMaybeConResto restoCadena
        (off, r2) <- readMaybeConResto r1
        patron    <- readMaybe r2
        return $ DatosEnemigo ident tipo periodo esMortal tam off patron
    _ -> Nothing

-- 2. parsearFichero -> Como en la Tarea 3, interpreta las lineas de un nivel y devuelve sus datos
-- Si falta algun elemento o hay datos invalidos, devuelve el error. 
-- Ahora también lee `META OFFSET: x,y, TIPOS DE ENEMIGO: t1, t2` y todas las líneas `ENEMIGO k: Errores (FormatoInvalido)`
parsearFichero :: [String] -> Either ErrorNivel NivelData 
parsearFichero lineas = case break (== "---") lineas of 
    (_, [])                    -> Left (FormatoInvalido "falta el separador '---'") 
    (cabecera, "---":mapaTexto) -> do 
        nombre <- maybeToEither (FormatoInvalido "falta la clave 'NOMBRE: '") (buscarClave "NOMBRE: " cabecera) 
        fondosStr <- maybeToEither (FormatoInvalido "falta la clave 'FONDOS: '") (buscarClave "FONDOS: " cabecera) 
        metaOffStr <- maybeToEither (FormatoInvalido "META OFFSET no valido") (buscarClave "META OFFSET: " cabecera) 
        tiposStr <- maybeToEither (FormatoInvalido "falta la clave 'TIPOS DE ENEMIGO: '") (buscarClave "TIPOS DE ENEMIGO: " cabecera) 
        fondosList <- maybeToEither (FormatoInvalido "FONDOS no validos") (mapM readMaybe (splitOn ',' fondosStr)) 
        metaOff <- maybeToEither (FormatoInvalido "META OFFSET no valido") (readMaybe ("(" ++ metaOffStr ++ ")")) 
        
        let tiposList = filter (not . null) (map (dropWhile (== ' ')) (splitOn ',' tiposStr)) 
        
        -- Extraer enemigos declarados en la cabecera ("ENEMIGO k: ...") 
        enemigosList <- parsearEnemigosCabecera cabecera

        let grid = parsearGridMapa mapaTexto
            mat  = gridAMatriz grid
            mapaEnemigos = M.fromList [(idDatos d, d) | d <- enemigosList]
        
        return $ NivelData nombre fondosList mat metaOff mapaEnemigos tiposList 
    _ -> Left (FormatoInvalido "No hay mapa tras '---'")

-- Funcion Auxiliar: Lee las declaraciones consecutivas de enemigos
parsearEnemigosCabecera :: [String] -> Either ErrorNivel [DatosEnemigo]
parsearEnemigosCabecera [] = Right [] 
parsearEnemigosCabecera cabecera = aux 1
    where
        -- Lee el enemigo n y continua con el siguiente
        aux :: Int -> Either ErrorNivel [DatosEnemigo]
        aux n = case buscarClave clave cabecera of
            Nothing -> Right []
            Just texto -> do
                d <- maybeToEither
                    (FormatoInvalido mensaje)
                    (parsearEnemigo texto)
                ds <- aux (n+1)
                return (d:ds)
            where
                clave = "ENEMIGO " ++ show n ++ ":"
                mensaje = "ENEMIGO " ++ show n ++ " mal formado"

parsearGridMapa :: [String] -> Grid 
parsearGridMapa = parsearGrid . filter (not . null)

-- 3. validarNivel -> Valida un Nivel devolviendo su información si tiene una META o un Left con un error si no se encuentra 
validarNivel :: NivelData -> Either ErrorNivel NivelData 
validarNivel nd 
    | numMetas == 0 = Left NivelSinMeta 
    | numMetas > 1  = Left (NivelConVariasMetas numMetas) 
    | not (null enemigosDesc) = Left (EnemigoDesconocido (head enemigosDesc)) 
    | otherwise = Right nd 
    where 
        mat = matrizNivel nd 
        numMetas = length (posicionesDe esMeta mat) 
        enemigosEnMapa = [ ident | (_, InicioEnemigo ident) <- assocs mat ] 
        enemigosDesc = filter (`M.notMember` enemigosData nd) enemigosEnMapa 

-- Composición de parsearFichero y validarNivel con el operador >>= 
parsearNivelCompleto :: [String] -> Either ErrorNivel NivelData 
parsearNivelCompleto lineas = parsearFichero lineas >>= validarNivel

-- 4. gridAPlataformas -> Dada una Matriz, crea una plataforma por cada celda sólida de la matriz
gridAPlataformas :: Matriz -> [Plataforma]
gridAPlataformas m = [Plataforma (x, y, anchoBaldosa, altoBaldosa) | pos <- posicionesDe esSolido m, 
                                                                     let (x, y) = posicionMundo m pos]

-- 5. metasDesdeMatriz -> Dada un Matriz y un vector, construye las metas de la matriz aplicando su desplazamiento
metasDesdeMatriz :: Vector2D -> Matriz -> [Meta]
metasDesdeMatriz (xo,yo) m = [ Meta (x + anchoBaldosa / 2 + xo, y + yo) | pos <- posicionesDe esMeta m,
                                                                          let (x,y) = posicionMundo m pos]

-- 6. enemigosDesdeMatriz -> Construye los enemigos declarados en la matriz
-- y los numera consecutivamente desde cero
enemigosDesdeMatriz :: M.Map String DatosEnemigo -> Matriz -> M.Map Int Enemigo
enemigosDesdeMatriz datos m = M.fromList (zip [0..] enemigos)
    where
        enemigos = [ crearEnemigo m pos d | (pos, InicioEnemigo ident) <- assocs m, 
                                            Just d <- [M.lookup ident datos]]

-- Funcion Auxiliar: crearEnemigo -> Construye un enemigo a partir de sus datos y su celda
crearEnemigo :: Matriz -> Pos -> DatosEnemigo -> Enemigo
crearEnemigo m pos d = Enemigo {
    idEnemigo = idDatos d,
    posEnemigo = (x + anchoBaldosa / 2, y + h/2),
    velEnemigo = velocidadInicial,
    dimEnemigo = tamEnemigo d,
    hitOffSet = offSetCaja d,
    patronMov = patronDatos d,
    periodoMov = periodoDatos d,
    contador = 0,
    indicePatron = 0,
    tiempoMuerte = Nothing,
    puedeMorir = mortal d
} where
    (x,y) = posicionMundo m pos
    (_, h) = tamEnemigo d
    velocidadInicial = case patronDatos d of
        []    -> (0,0)
        (v:_) -> v