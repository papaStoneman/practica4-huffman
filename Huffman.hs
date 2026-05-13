-- ============================================================
-- Módulo: Huffman
-- Descripción: Implementación completa del algoritmo de Huffman
--   para compresión y descompresión de archivos.
--   Incluye: análisis de frecuencias, construcción del árbol,
--   generación de códigos, empaquetado de bits, serialización
--   del árbol y operaciones de fichero.
-- ============================================================
module Huffman
  ( HuffTree(..)
  , CodeTable
  , freq
  , countFreqs
  , buildTree
  , generateCodes
  , encodeBits
  , decodeBits
  , packBits
  , unpackBits
  , serializeTree
  , deserializeTree
  , compressFile
  , decompressFile
  , encodeWord32
  , decodeWord32
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import           Data.Word       (Word8, Word32)
import           Data.Bits       (shiftL, shiftR, (.|.), testBit)
import           Data.List       (foldl')

-- ============================================================
-- Tipos de datos
-- ============================================================

-- | Árbol de Huffman
data HuffTree
  = Leaf   !Int !Word8           -- ^ Hoja: frecuencia y valor del byte
  | Branch !Int HuffTree HuffTree -- ^ Rama: frecuencia, izquierda, derecha
  deriving (Show, Eq, Read)

-- | Tabla de códigos: mapea cada byte a su secuencia de bits
type CodeTable = Map.Map Word8 [Bool]

-- | Obtener la frecuencia de un nodo del árbol
freq :: HuffTree -> Int
freq (Leaf f _)     = f
freq (Branch f _ _) = f

-- ============================================================
-- Análisis de frecuencias
-- ============================================================

-- | Contar la frecuencia de cada byte en un ByteString
countFreqs :: BS.ByteString -> Map.Map Word8 Int
countFreqs = BS.foldl' (\m b -> Map.insertWith (+) b 1 m) Map.empty

-- ============================================================
-- Construcción del árbol de Huffman
-- ============================================================

-- | Construir un árbol de Huffman a partir de un mapa de frecuencias.
--   Devuelve Nothing si el mapa está vacío.
--   Utiliza una lista ordenada como cola de prioridad: en cada paso
--   se extraen los dos nodos de menor frecuencia, se fusionan en un
--   nuevo nodo Branch y se reinsertan en orden.
buildTree :: Map.Map Word8 Int -> Maybe HuffTree
buildTree freqMap
  | Map.null freqMap = Nothing
  | otherwise        = Just $ build $ sortByFreq leaves
  where
    leaves      = map (\(b, f) -> Leaf f b) $ Map.toList freqMap
    sortByFreq  = foldr (insertSorted cmpFreq) []
    cmpFreq a b = compare (freq a) (freq b)

    build [t]          = t
    build (t1:t2:rest) =
      let merged = Branch (freq t1 + freq t2) t1 t2
      in  build $ insertSorted cmpFreq merged rest
    build []           = error "buildTree: lista vacía (imposible)"

-- | Insertar un elemento en una lista manteniendo el orden
insertSorted :: (a -> a -> Ordering) -> a -> [a] -> [a]
insertSorted _   x []     = [x]
insertSorted cmp x (y:ys)
  | cmp x y /= GT = x : y : ys
  | otherwise      = y : insertSorted cmp x ys

-- ============================================================
-- Generación de la tabla de códigos
-- ============================================================

-- | Generar la tabla de códigos recorriendo el árbol.
--   Izquierda = False (0), Derecha = True (1).
--   Caso especial: si solo hay un byte, se le asigna el código [False].
generateCodes :: HuffTree -> CodeTable
generateCodes (Leaf _ b) = Map.singleton b [False]
generateCodes tree       = go [] tree
  where
    go prefix (Leaf _ b)       = Map.singleton b (reverse prefix)
    go prefix (Branch _ l r)   =
      Map.union (go (False : prefix) l)
                (go (True  : prefix) r)

-- ============================================================
-- Codificación y decodificación de bits
-- ============================================================

-- | Codificar un ByteString como secuencia de bits usando la tabla
encodeBits :: CodeTable -> BS.ByteString -> [Bool]
encodeBits codes = concatMap lookupCode . BS.unpack
  where
    lookupCode b = case Map.lookup b codes of
      Just bits -> bits
      Nothing   -> error $ "encodeBits: byte sin código: " ++ show b

-- | Decodificar una secuencia de bits usando el árbol de Huffman.
--   origSize indica cuántos bytes originales producir.
decodeBits :: HuffTree -> Int -> [Bool] -> BS.ByteString
decodeBits (Leaf _ b) origSize _    = BS.pack $ replicate origSize b
decodeBits tree       origSize bits = BS.pack $ take origSize $ go tree bits
  where
    go (Leaf _ b)       rest         = b : go tree rest
    go _                []           = []
    go (Branch _ l _)   (False:rest) = go l rest
    go (Branch _ _ r)   (True :rest) = go r rest

-- ============================================================
-- Empaquetado y desempaquetado de bits
-- ============================================================

-- | Empaquetar una lista de bits en bytes.
--   Devuelve (número de bits de relleno, bytes empaquetados).
packBits :: [Bool] -> (Int, BS.ByteString)
packBits [] = (0, BS.empty)
packBits bits =
  let padding    = (8 - length bits `mod` 8) `mod` 8
      paddedBits = bits ++ replicate padding False
  in  (padding, BS.pack $ map bitsToWord8 $ chunksOf 8 paddedBits)
  where
    bitsToWord8 :: [Bool] -> Word8
    bitsToWord8 = foldl' (\acc b -> acc `shiftL` 1 .|. boolToW8 b) 0

    boolToW8 True  = 1
    boolToW8 False = 0

-- | Dividir una lista en trozos de tamaño n
chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (chunk, rest) = splitAt n xs
                in  chunk : chunksOf n rest

-- | Desempaquetar bytes a bits, eliminando los bits de relleno
unpackBits :: Int -> BS.ByteString -> [Bool]
unpackBits padding bs =
  let allBits = concatMap word8ToBits $ BS.unpack bs
  in  take (length allBits - padding) allBits
  where
    word8ToBits :: Word8 -> [Bool]
    word8ToBits w = map (testBit w) [7, 6 .. 0]

-- ============================================================
-- Serialización del árbol de Huffman
-- ============================================================

-- | Serializar el árbol a bytes.
--   Formato: Hoja  -> 0x00 ++ byte_valor
--            Rama  -> 0x01 ++ subárbol_izq ++ subárbol_der
serializeTree :: HuffTree -> BS.ByteString
serializeTree (Leaf _ b)       = BS.pack [0x00, b]
serializeTree (Branch _ l r)   =
  BS.concat [BS.singleton 0x01, serializeTree l, serializeTree r]

-- | Deserializar el árbol desde bytes.
--   Devuelve (árbol, bytes restantes).
deserializeTree :: BS.ByteString -> (HuffTree, BS.ByteString)
deserializeTree bs = case BS.uncons bs of
  Nothing        -> error "deserializeTree: datos vacíos"
  Just (0x00, r) -> case BS.uncons r of
    Nothing       -> error "deserializeTree: falta valor de hoja"
    Just (b, r')  -> (Leaf 0 b, r')
  Just (0x01, r) ->
    let (left,  r')  = deserializeTree r
        (right, r'') = deserializeTree r'
    in  (Branch 0 left right, r'')
  Just (tag, _)  -> error $ "deserializeTree: tag inválido: " ++ show tag

-- ============================================================
-- Codificación/decodificación de Word32 (big-endian)
-- ============================================================

encodeWord32 :: Word32 -> BS.ByteString
encodeWord32 w = BS.pack
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral  w
  ]

decodeWord32 :: BS.ByteString -> Word32
decodeWord32 bs =
  let [b0, b1, b2, b3] = map fromIntegral $ BS.unpack $ BS.take 4 bs
  in  (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3

-- ============================================================
-- Compresión y descompresión de archivos
-- ============================================================

-- Formato del archivo .huff:
--   Bytes 0-3:   Número mágico "HUFF"
--   Bytes 4-7:   Tamaño original (Word32, big-endian)
--   Byte  8:     Número de bits de relleno
--   Bytes 9-12:  Tamaño del árbol serializado (Word32)
--   Bytes 13..:  Árbol serializado
--   Resto:       Datos comprimidos

magicNumber :: BS.ByteString
magicNumber = BS.pack [0x48, 0x55, 0x46, 0x46]  -- "HUFF"

-- | Comprimir un archivo y escribir el resultado.
--   Devuelve una cadena con estadísticas de la compresión.
compressFile :: FilePath -> FilePath -> IO String
compressFile inputPath outputPath = do
  input <- BS.readFile inputPath
  if BS.null input
    then do
      -- Archivo vacío: solo cabecera
      let header = BS.concat [magicNumber, encodeWord32 0, BS.singleton 0,
                              encodeWord32 0]
      BS.writeFile outputPath header
      return "Archivo vacío comprimido (solo cabecera)."
    else do
      let freqs    = countFreqs input
          Just tree = buildTree freqs
          codes    = generateCodes tree
          bits     = encodeBits codes input
          (pad, packed) = packBits bits
          treeData = serializeTree tree
          origSize = fromIntegral (BS.length input) :: Word32
          treeSize = fromIntegral (BS.length treeData) :: Word32
          header   = BS.concat
            [ magicNumber
            , encodeWord32 origSize
            , BS.singleton (fromIntegral pad)
            , encodeWord32 treeSize
            ]
          output   = BS.concat [header, treeData, packed]
      BS.writeFile outputPath output
      let ratio = (1.0 - fromIntegral (BS.length output)
                       / fromIntegral (BS.length input)) * 100 :: Double
      return $ unlines
        [ "=== Compresión completada ==="
        , "Archivo original:  " ++ inputPath
        , "Archivo comprimido: " ++ outputPath
        , "Tamaño original:   " ++ show (BS.length input) ++ " bytes"
        , "Tamaño comprimido: " ++ show (BS.length output) ++ " bytes"
        , "Ratio de compresión: " ++ showRatio ratio ++ "%"
        , "Bytes únicos:      " ++ show (Map.size freqs)
        ]

-- | Descomprimir un archivo .huff
decompressFile :: FilePath -> FilePath -> IO String
decompressFile inputPath outputPath = do
  input <- BS.readFile inputPath
  -- Verificar número mágico
  let (magic, rest0) = BS.splitAt 4 input
  if magic /= magicNumber
    then return "Error: el archivo no tiene formato HUFF válido."
    else do
      let origSize = decodeWord32 rest0
          rest1    = BS.drop 4 rest0
          padding  = fromIntegral (BS.head rest1) :: Int
          rest2    = BS.drop 1 rest1
          treeSize = decodeWord32 rest2
          rest3    = BS.drop 4 rest2
      if origSize == 0
        then do
          BS.writeFile outputPath BS.empty
          return "Archivo vacío descomprimido."
        else do
          let (treeData, compData) = BS.splitAt (fromIntegral treeSize) rest3
              (tree, _)  = deserializeTree treeData
              bits       = unpackBits padding compData
              original   = decodeBits tree (fromIntegral origSize) bits
          BS.writeFile outputPath original
          return $ unlines
            [ "=== Descompresión completada ==="
            , "Archivo comprimido: " ++ inputPath
            , "Archivo restaurado: " ++ outputPath
            , "Tamaño restaurado:  " ++ show (BS.length original) ++ " bytes"
            ]

-- | Formatear ratio con 2 decimales
showRatio :: Double -> String
showRatio d =
  let n = round (d * 100) :: Int
      整数 = n `div` 100
      frac = abs n `mod` 100
      fracStr = (if frac < 10 then "0" else "") ++ show frac
  in  show 整数 ++ "." ++ fracStr
