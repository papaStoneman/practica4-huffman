
--Este módulo se encarga de comprimir y descomprimir archivos con el algoritmo de Huffman.
--Sigue este orden: bytes -> frecuencias -> árbol -> tabla de códigos -> bits -> bytes empaquetados -> archivo.

module Huffman
  ( ArbolHuff(..)
  , TablaCodigos
  , frecuencia
  , contarFrecuencias
  , construirArbol
  , generarCodigos
  , codificarBits
  , decodificarBits
  , empaquetarBits
  , desempaquetarBits
  , serializarArbol
  , deserializarArbol
  , comprimirArchivo
  , descomprimirArchivo
  , codificarWord32
  , decodificarWord32
  ) where

import qualified Data.ByteString as BS --esto es para guardar bien los bits.
import qualified Data.Map.Strict as Map --esto es para guardar las frecuencias y los códigos.
import Data.Word (Word8, Word32) --Word8 para bytes, Word32 para tamaños.
import Data.Bits (shiftL, shiftR, (.|.), testBit) --esto es para poder hacer operaciones con bits.
import Data.List (foldl')

-- Estructura del árbol.
data ArbolHuff = Hoja !Int !Word8 | Rama !Int ArbolHuff ArbolHuff deriving (Show, Eq, Read)
type TablaCodigos = Map.Map Word8 [Bool]

frecuencia :: ArbolHuff -> Int
frecuencia (Hoja f _) = f
frecuencia (Rama f _ _) = f
--esto cuenta la frecuencia de cada byte.
contarFrecuencias :: BS.ByteString -> Map.Map Word8 Int 
contarFrecuencias = BS.foldl' (\m b -> Map.insertWith (+) b 1 m) Map.empty
--Si b no está lo añade y si b está suma 1

--constructor del árbol
construirArbol :: Map.Map Word8 Int -> Maybe ArbolHuff
construirArbol mapaFrecuencias
  | Map.null mapaFrecuencias = Nothing
  | otherwise = Just $ construir $ ordenarPorFrecuencia hojas
  where
    hojas = map (\(b, f) -> Hoja f b) $ Map.toList mapaFrecuencias
    ordenarPorFrecuencia = foldr (insertarOrdenado compararFrecuencia) []
    compararFrecuencia a b = compare (frecuencia a) (frecuencia b)
    --Coge los dos más pequeños, los une y los vuelve a meter en la lista ordenadamente
    construir [t] = t
    construir (t1:t2:resto) = 
      let fusionado = Rama (frecuencia t1 + frecuencia t2) t1 t2
      in construir $ insertarOrdenado compararFrecuencia fusionado resto
    construir [] = error "construirArbol: lista vacía (imposible)"
-- base del algoritmo
insertarOrdenado :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertarOrdenado _ x [] = [x]
insertarOrdenado cmp x (y:ys)
  | cmp x y /= GT = x : y : ys -- hay que poner GT para poder comparar x e y ya que no son numeros.
  | otherwise = y : insertarOrdenado cmp x ys

--generamos el codigo del arbol para poder traducirlo luego.
generarCodigos :: ArbolHuff -> TablaCodigos
generarCodigos (Hoja _ b) = Map.singleton b [False] --esto es por si tenemos un árbol con solo un tipo de hoja
generarCodigos arbol = ir [] arbol
  where -- es más fácil añadir al principio que al final de la lista, así que primero añadimos y luego lo invertimos con reverse.
    ir prefijo (Hoja _ b) = Map.singleton b (reverse prefijo) 
    ir prefijo (Rama _ l r) = Map.union (ir (False : prefijo) l) (ir (True : prefijo) r) -- la izq es false (0) y la drecha es true (1).

codificarBits :: TablaCodigos -> BS.ByteString -> [Bool]
codificarBits codigos = concatMap buscarCodigo . BS.unpack
  where --para pasar el string a bits
    buscarCodigo b = case Map.lookup b codigos of
      Just bits -> bits
      Nothing -> error $ "codificarBits: byte sin código: " ++ show b

--tamañoOriginal indica cuántos bytes originales producir.
decodificarBits :: ArbolHuff -> Int -> [Bool] -> BS.ByteString
decodificarBits (Hoja _ b) tamañoOriginal _ = BS.pack $ replicate tamañoOriginal b
decodificarBits arbol tamañoOriginal bits = BS.pack $ take tamañoOriginal $ ir arbol bits
  where--recorre el arbol y decodifica los bits.
    ir (Hoja _ b) resto = b : ir arbol resto --cuando llega a una hoja, añade el byte y vuelve al arbol.
    ir _ [] = [] --si no hay bits, devuelve vacío.
    ir (Rama _ l _) (False:resto) = ir l resto --si el bit es 0, va a la izquierda.
    ir (Rama _ _ r) (True :resto) = ir r resto --si el bit es 1, va a la derecha.

--Empaqueta los bits en bytes para poder guardarlos.
empaquetarBits :: [Bool] -> (Int, BS.ByteString)
empaquetarBits [] = (0, BS.empty)
empaquetarBits bits =
  let relleno = (8 - length bits `mod` 8) `mod` 8 --relleno de 0 para que sea multiplo de 8
      bitsConRelleno = bits ++ replicate relleno False
  in (relleno, BS.pack $ map bitsAWord8 $ enTrozos 8 bitsConRelleno)
  where--convierte una lista de bits en bytes
    bitsAWord8 :: [Bool] -> Word8
    bitsAWord8 = foldl' (\acc b -> acc `shiftL` 1 .|. boolAW8 b) 0

    boolAW8 True = 1
    boolAW8 False = 0

--divide una lista en trozos iguales
enTrozos :: Int -> [a] -> [[a]]
enTrozos _ [] = []
enTrozos n xs = let (trozo, resto) = splitAt n xs
                in  trozo : enTrozos n resto

--aquí hacemos lo contrario, desempaquetamos y quitamos el relleno.
desempaquetarBits :: Int -> BS.ByteString -> [Bool]
desempaquetarBits relleno bs =
  let todosBits= concatMap word8ABits $ BS.unpack bs--
  in  take (length todosBits -relleno) todosBits
  where--convierte bytes a bits
    word8ABits :: Word8 -> [Bool]
    word8ABits w = map (testBit w) [7, 6 .. 0]

--Hacemos una copia del arbol en forma de bits para guardarla.
--0x00 es una hoja y 0x01 es una rama. (primero el tipo y luego el valor).
serializarArbol :: ArbolHuff -> BS.ByteString
serializarArbol (Hoja _ b) = BS.pack [0x00, b]
serializarArbol (Rama _ l r) =
  BS.concat [BS.singleton 0x01, serializarArbol l, serializarArbol r]

--Hacemos lo contrario, desempaquetamos el arbol.
deserializarArbol :: BS.ByteString -> (ArbolHuff, BS.ByteString)
deserializarArbol bs = case BS.uncons bs of
  Nothing -> error "deserializarArbol: datos vacíos"
  Just (0x00, r) -> case BS.uncons r of
    Nothing -> error "deserializarArbol: falta valor de hoja"
    Just (b, r') -> (Hoja 0 b, r')
  Just (0x01, r) ->
    let (izq, r') = deserializarArbol r
        (der, r'')  = deserializarArbol r'
    in  (Rama 0 izq der, r'')
  Just (etiqueta, _) -> error $ "deserializarArbol: etiqueta inválida: " ++ show etiqueta

-- convierte un nº de 32 bits en 4 bytes con big endian
codificarWord32 :: Word32 -> BS.ByteString
codificarWord32 w = BS.pack
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral  w
  ]

decodificarWord32 :: BS.ByteString -> Word32
decodificarWord32 bs =
  let [b0, b1, b2, b3] = map fromIntegral $ BS.unpack $ BS.take 4 bs
  in  (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3

--formato del archivo
--Bytes 0-3: Número mágico "HUFF"
--Bytes 4-7: Tamaño original (Word32, big-endian)
--Byte 8: Número de bits de relleno
--Bytes 9-12: Tamaño del árbol serializado (Word32)
--Bytes 13..: Árbol serializado
--Resto: Datos comprimidos

numeroMagico :: BS.ByteString
numeroMagico = BS.pack [0x48, 0x55, 0x46, 0x46]  -- "HUFF"

--Esta función parece muy compleja pero lo que hace es simplemente llamar a las anteriores.
-- formato del archivo: [HUFF 4B][tamaño original 4B][bits relleno 1B][tamaño árbol 4B][árbol][datos]
comprimirArchivo :: FilePath -> FilePath -> IO String
comprimirArchivo rutaEntrada rutaSalida = do
  entrada <- BS.readFile rutaEntrada
  if BS.null entrada
    then do
      let cabecera = BS.concat [numeroMagico, codificarWord32 0, BS.singleton 0,
                                codificarWord32 0]
      BS.writeFile rutaSalida cabecera
      return "Archivo vacío comprimido (solo cabecera)."
    else do
      let frecuencias = contarFrecuencias entrada
          Just arbol = construirArbol frecuencias
          codigos = generarCodigos arbol
          bits = codificarBits codigos entrada
          (relleno, empaquetado) = empaquetarBits bits
          datosArbol = serializarArbol arbol
          tamañoOriginal = fromIntegral (BS.length entrada) :: Word32
          tamañoArbol = fromIntegral (BS.length datosArbol) :: Word32
          cabecera = BS.concat
            [ numeroMagico
            , codificarWord32 tamañoOriginal
            , BS.singleton (fromIntegral relleno)
            , codificarWord32 tamañoArbol
            ]
          salida = BS.concat [cabecera, datosArbol, empaquetado]
      BS.writeFile rutaSalida salida
      let tasa = (1.0 - fromIntegral (BS.length salida)
                       / fromIntegral (BS.length entrada)) * 100 :: Double
      return $ unlines
        [ "Compresion completada."
        , "Original:   " ++ rutaEntrada ++ " (" ++ show (BS.length entrada) ++ " bytes)"
        , "Comprimido: " ++ rutaSalida  ++ " (" ++ show (BS.length salida)  ++ " bytes)"
        , "Ratio: " ++ show tasa ++ "%"
        , "Bytes unicos: " ++ show (Map.size frecuencias)
        ]

-- Descomprimir un archivo .huff, lo mismo que la anterior, llamamos a todo.
-- formato del archivo: [HUFF 4B][tamaño original 4B][bits relleno 1B][tamaño árbol 4B][árbol][datos]
descomprimirArchivo :: FilePath -> FilePath -> IO String
descomprimirArchivo rutaEntrada rutaSalida = do
  entrada <- BS.readFile rutaEntrada
  let (numMagico, resto0) = BS.splitAt 4 entrada
  if numMagico /= numeroMagico
    then return "Error: el archivo no tiene formato HUFF válido."
    else do
      let tamañoOriginal = decodificarWord32 resto0
          resto1 = BS.drop 4 resto0
          relleno = fromIntegral (BS.head resto1) :: Int
          resto2 = BS.drop 1 resto1
          tamañoArbol = decodificarWord32 resto2
          resto3 = BS.drop 4 resto2
      if tamañoOriginal == 0
        then do
          BS.writeFile rutaSalida BS.empty
          return "Archivo vacío descomprimido."
        else do
          let (datosArbol, datosComprimidos) = BS.splitAt (fromIntegral tamañoArbol) resto3
              (arbol, _) = deserializarArbol datosArbol
              bits = desempaquetarBits relleno datosComprimidos
              original = decodificarBits arbol (fromIntegral tamañoOriginal) bits
          BS.writeFile rutaSalida original

          return $ unlines
            [ "Descompresion completada."
            , "Comprimido: " ++ rutaEntrada
            , "Restaurado: " ++ rutaSalida ++ " (" ++ show (BS.length original) ++ " bytes)"
            ]

