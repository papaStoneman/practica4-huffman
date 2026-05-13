-- ============================================================
-- Módulo: RLE (Run-Length Encoding)
-- Descripción: Implementación del algoritmo de compresión
--   Run-Length Encoding, especialmente eficaz para archivos
--   con muchas repeticiones consecutivas del mismo byte.
-- ============================================================
module RLE
  ( rleCompress
  , rleDecompress
  , rleCompressFile
  , rleDecompressFile
  ) where

import qualified Data.ByteString as BS
import           Data.Word       (Word8, Word32)
import           Data.Bits       (shiftL, shiftR, (.|.))

-- ============================================================
-- Formato de archivo .rle:
--   Bytes 0-2:   Número mágico "RLE"
--   Byte  3:     Versión (0x01)
--   Bytes 4-7:   Tamaño original (Word32, big-endian)
--   Bytes 8..:   Datos RLE (pares byte, count)
--
-- Formato de datos RLE:
--   Secuencia de pares (byte_valor, count) donde count es 1-255.
--   Repeticiones > 255 se codifican con múltiples pares.
-- ============================================================

magicRLE :: BS.ByteString
magicRLE = BS.pack [0x52, 0x4C, 0x45, 0x01]  -- "RLE" + versión 1

-- ============================================================
-- Codificación y decodificación
-- ============================================================

-- | Encontrar runs (secuencias de bytes iguales consecutivos)
findRuns :: [Word8] -> [(Word8, Int)]
findRuns []     = []
findRuns (x:xs) =
  let (same, rest) = span (== x) xs
  in  (x, length same + 1) : findRuns rest

-- | Codificar un run como pares (byte, count) con count máximo 255
encodeRun :: Word8 -> Int -> [Word8]
encodeRun _ 0 = []
encodeRun b n
  | n <= 255  = [b, fromIntegral n]
  | otherwise = b : 255 : encodeRun b (n - 255)

-- | Comprimir un ByteString usando RLE
rleCompress :: BS.ByteString -> BS.ByteString
rleCompress bs
  | BS.null bs = BS.empty
  | otherwise  = BS.pack $ concatMap (uncurry encodeRun) $ findRuns $ BS.unpack bs

-- | Descomprimir un ByteString codificado con RLE
rleDecompress :: BS.ByteString -> BS.ByteString
rleDecompress bs = BS.pack $ go $ BS.unpack bs
  where
    go []       = []
    go [_]      = error "rleDecompress: datos RLE inválidos (número impar de bytes)"
    go (b:n:rest) = replicate (fromIntegral n) b ++ go rest

-- ============================================================
-- Word32 encoding (big-endian)
-- ============================================================

encW32 :: Word32 -> BS.ByteString
encW32 w = BS.pack
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral  w
  ]

decW32 :: BS.ByteString -> Word32
decW32 bs =
  let [b0, b1, b2, b3] = map fromIntegral $ BS.unpack $ BS.take 4 bs
  in  (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3

-- ============================================================
-- Operaciones de archivo
-- ============================================================

-- | Comprimir un archivo usando RLE
rleCompressFile :: FilePath -> FilePath -> IO String
rleCompressFile inputPath outputPath = do
  input <- BS.readFile inputPath
  let compressed = rleCompress input
      origSize   = fromIntegral (BS.length input) :: Word32
      output     = BS.concat [magicRLE, encW32 origSize, compressed]
  BS.writeFile outputPath output
  let ratio = (1.0 - fromIntegral (BS.length output)
                   / fromIntegral (max 1 (BS.length input))) * 100 :: Double
  return $ unlines
    [ "=== Compresión RLE completada ==="
    , "Archivo original:  " ++ inputPath
    , "Archivo comprimido: " ++ outputPath
    , "Tamaño original:   " ++ show (BS.length input) ++ " bytes"
    , "Tamaño comprimido: " ++ show (BS.length output) ++ " bytes"
    , "Ratio de compresión: " ++ showR ratio ++ "%"
    , ""
    , "Nota: RLE es más eficaz con archivos que contienen"
    , "muchas repeticiones consecutivas del mismo byte."
    , if ratio < 0
        then "⚠  El archivo se ha expandido. RLE no es adecuado para estos datos."
        else "✓  Compresión exitosa."
    ]

-- | Descomprimir un archivo .rle
rleDecompressFile :: FilePath -> FilePath -> IO String
rleDecompressFile inputPath outputPath = do
  input <- BS.readFile inputPath
  let (magic, rest0) = BS.splitAt 4 input
  if magic /= magicRLE
    then return "Error: el archivo no tiene formato RLE válido."
    else do
      let origSize = decW32 rest0
          rleData  = BS.drop 4 rest0
          original = rleDecompress rleData
      BS.writeFile outputPath $ BS.take (fromIntegral origSize) original
      return $ unlines
        [ "=== Descompresión RLE completada ==="
        , "Archivo comprimido: " ++ inputPath
        , "Archivo restaurado: " ++ outputPath
        , "Tamaño restaurado:  " ++ show origSize ++ " bytes"
        ]

-- | Formatear ratio
showR :: Double -> String
showR d =
  let n = round (d * 100) :: Int
      i = n `div` 100
      f = abs n `mod` 100
      fs = (if f < 10 then "0" else "") ++ show f
  in  show i ++ "." ++ fs
