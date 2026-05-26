
--El RLE es un algoritmo hecho especialmente para archivos con muchas repeticiones de bytes seguidos.
--Funciona guardando el byte que se repite y el número de veces que se repite.
--"AAAAAABBB" se convierte en "A6B3".

module RLE
  ( rleComprimir
  , rleDescomprimir
  , rleComprimirArchivo
  , rleDescomprimirArchivo
  ) where

import qualified Data.ByteString as BS
import Data.Word (Word8, Word32)
import Data.Bits (shiftL, shiftR, (.|.))

-- Formato de archivo .rle:
--   Bytes 0-2: Número mágico "RLE"
--   Byte  3: Versión (0x01)
--   Bytes 4-7: Tamaño original (Word32, big-endian)
--   Bytes 8..: Datos RLE (pares byte, count)

magicRLE :: BS.ByteString
magicRLE = BS.pack [0x52, 0x4C, 0x45, 0x01]  -- "RLE" + versión 1
--guardamos lo de version 1 porque tenemos espacio y es buena práctica darte la opción de tener más versiones.

--Simplemente encuentra las rachas de bytes iguales consecutivos
encontrarRachas :: [Word8] -> [(Word8, Int)]
encontrarRachas []= []
encontrarRachas (x:xs) =
  let (iguales, resto) = span (== x) xs--separa los que son iguales de los que son diferentes
  in (x, length iguales + 1) : encontrarRachas resto

--cuenta la cantidad de valores en la racha (max 255)
codificarRacha :: Word8 -> Int -> [Word8]
codificarRacha _ 0 = [] --si el tamaño de la racha es 0 entonces devolvemos la vacía.
codificarRacha b n
  | n <= 255 =[b, fromIntegral n]
  | otherwise = b : 255 : codificarRacha b (n - 255)

rleComprimir :: BS.ByteString -> BS.ByteString
rleComprimir bs
  | BS.null bs= BS.empty
  | otherwise = BS.pack $ concatMap (uncurry codificarRacha) $ encontrarRachas $ BS.unpack bs

rleDescomprimir :: BS.ByteString -> BS.ByteString
rleDescomprimir bs = BS.pack $ ir $ BS.unpack bs
  where
    ir [] =[]
    ir [_] = error "rleDescomprimir: datos RLE inválidos"
    ir (b:n:resto) = replicate (fromIntegral n) b ++ ir resto

--convierte word32 a bytes (big-endian)
codW32 :: Word32 -> BS.ByteString
codW32 w = BS.pack
  [ fromIntegral (w `shiftR` 24)
  , fromIntegral (w `shiftR` 16)
  , fromIntegral (w `shiftR` 8)
  , fromIntegral  w
  ]

decodW32 :: BS.ByteString -> Word32
decodW32 bs =
  let [b0, b1, b2, b3] = map fromIntegral $ BS.unpack $ BS.take 4 bs
  in (b0 `shiftL` 24) .|. (b1 `shiftL` 16) .|. (b2 `shiftL` 8) .|. b3

--Orquestrador de comprimir el archivo, llama a todas las funciones anteriores
--[RLE 3B + versión 1B][tamaño original 4B][datos RLE]
rleComprimirArchivo :: FilePath -> FilePath -> IO String
rleComprimirArchivo rutaEntrada rutaSalida = do
  entrada <- BS.readFile rutaEntrada
  let comprimido =rleComprimir entrada
      tamañoOriginal= fromIntegral (BS.length entrada) :: Word32
      salida = BS.concat [magicRLE, codW32 tamañoOriginal, comprimido]
  BS.writeFile rutaSalida salida
  let tasa = (1.0 - fromIntegral (BS.length salida) / fromIntegral (max 1 (BS.length entrada))) * 100 :: Double
  return $ unlines
    [ "Compresion RLE completada."
    , "Original:" ++ rutaEntrada ++ " (" ++ show (BS.length entrada) ++ " bytes)"
    , "Comprimido: " ++ rutaSalida ++ " (" ++ show (BS.length salida) ++ " bytes)"
    , "Ratio: " ++ show tasa ++ "%"
    ]

--Orquestrador de descomprimir el archivo, llama a todas las funciones anteriores
--[RLE 3B + versión 1B][tamaño original 4B][datos RLE]
rleDescomprimirArchivo :: FilePath -> FilePath -> IO String
rleDescomprimirArchivo rutaEntrada rutaSalida = do
  entrada <- BS.readFile rutaEntrada
  let (numMagico, resto0) = BS.splitAt 4 entrada
  if numMagico /= magicRLE
    then return "Error: el archivo no tiene formato RLE válido."
    else do
      let tamañoOriginal = decodW32 resto0
          datosRle= BS.drop 4 resto0
          original = rleDescomprimir datosRle
      BS.writeFile rutaSalida $ BS.take (fromIntegral tamañoOriginal) original
      return $ unlines
        [ "Descompresion RLE completada."
        , "Comprimido: " ++ rutaEntrada
        , "Restaurado: " ++ rutaSalida ++ " (" ++ show tamañoOriginal ++ " bytes)"
        ]
