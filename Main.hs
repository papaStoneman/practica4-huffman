-- ============================================================
-- Módulo: Main
-- Descripción: Interfaz de línea de comandos para el compresor
--   y descompresor de archivos usando Huffman y RLE.
--
-- Uso:
--   huffman compress   <entrada> <salida.huff>
--   huffman decompress <entrada.huff> <salida>
--   huffman analyze    <archivo>
--   huffman rle-compress   <entrada> <salida.rle>
--   huffman rle-decompress <entrada.rle> <salida>
--   huffman demo
-- ============================================================
module Main where

import           System.Environment  (getArgs)
import           System.IO           (hSetEncoding, stdout, stderr, utf8)
import qualified Data.ByteString     as BS
import qualified Data.Map.Strict     as Map
import           Data.Word           (Word8)
import           Data.Char           (ord)

import           Huffman
import           TreePrinter
import           RLE

-- ============================================================
-- Punto de entrada
-- ============================================================

main :: IO ()
main = do
  -- Configurar codificación UTF-8 para la consola
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8

  args <- getArgs
  case args of
    ["compress",   inp, out] -> compressFile inp out   >>= putStr
    ["decompress", inp, out] -> decompressFile inp out >>= putStr
    ["analyze",    path]     -> analyzeFile path
    ["rle-compress",   inp, out] -> rleCompressFile inp out   >>= putStr
    ["rle-decompress", inp, out] -> rleDecompressFile inp out >>= putStr
    ["demo"]                 -> runDemo
    _                        -> printUsage

-- ============================================================
-- Análisis de archivo
-- ============================================================

-- | Analizar un archivo: mostrar frecuencias, árbol y códigos
analyzeFile :: FilePath -> IO ()
analyzeFile path = do
  input <- BS.readFile path
  if BS.null input
    then putStrLn "El archivo está vacío."
    else do
      let freqs = countFreqs input
      case buildTree freqs of
        Nothing   -> putStrLn "No se pudo construir el árbol."
        Just tree -> do
          let codes = generateCodes tree
          putStrLn $ "Archivo: " ++ path
          putStrLn $ "Tamaño:  " ++ show (BS.length input) ++ " bytes"
          printFrequencyTable freqs
          printCodeTable codes
          printTree tree codes

          -- Mostrar ahorro teórico
          let origBits  = BS.length input * 8
              compBits  = sum [ f * length c
                              | (b, c) <- Map.toList codes
                              , let f = freqs Map.! b
                              ]
              treeCost  = BS.length (serializeTree tree) * 8
              totalComp = compBits + treeCost + 13 * 8  -- 13 bytes de cabecera
              savings   = (1.0 - fromIntegral totalComp
                               / fromIntegral origBits) * 100 :: Double
          putStrLn ""
          putStrLn "╔══════════════════════════════════════╗"
          putStrLn "║      ANÁLISIS DE COMPRESIÓN          ║"
          putStrLn "╚══════════════════════════════════════╝"
          putStrLn ""
          putStrLn $ "  Bits originales:    " ++ show origBits
          putStrLn $ "  Bits comprimidos:   " ++ show compBits
          putStrLn $ "  Coste del árbol:    " ++ show treeCost ++ " bits"
          putStrLn $ "  Coste cabecera:     " ++ show (13 * 8) ++ " bits"
          putStrLn $ "  Ahorro estimado:    " ++ take 5 (show savings) ++ "%"
          putStrLn ""

-- ============================================================
-- Demostración interactiva
-- ============================================================

-- | Ejecutar una demostración con un texto de ejemplo
runDemo :: IO ()
runDemo = do
  putStrLn ""
  putStrLn "╔══════════════════════════════════════════════════════╗"
  putStrLn "║     DEMOSTRACIÓN DEL ALGORITMO DE HUFFMAN           ║"
  putStrLn "╚══════════════════════════════════════════════════════╝"
  putStrLn ""

  let texto = "En un lugar de la Mancha, de cuyo nombre no quiero acordarme"
  putStrLn $ "Texto de ejemplo: \"" ++ texto ++ "\""
  putStrLn $ "Longitud: " ++ show (length texto) ++ " caracteres"
  putStrLn ""

  let bytes = BS.pack $ map (fromIntegral . ord) texto
      freqs = countFreqs bytes

  printFrequencyTable freqs

  case buildTree freqs of
    Nothing   -> putStrLn "Error: no se pudo construir el árbol."
    Just tree -> do
      let codes = generateCodes tree
      printCodeTable codes
      printTree tree codes

      -- Codificar y mostrar resultado
      let bits = encodeBits codes bytes
          (padding, packed) = packBits bits
      putStrLn "══════════════════════════════════════"
      putStrLn "  RESULTADO DE LA CODIFICACIÓN"
      putStrLn "══════════════════════════════════════"
      putStrLn ""
      putStrLn $ "  Bits totales:     " ++ show (length bits)
      putStrLn $ "  Bytes originales: " ++ show (BS.length bytes)
      putStrLn $ "  Bytes codificados: " ++ show (BS.length packed)
      putStrLn $ "  Bits de relleno:  " ++ show padding
      putStrLn ""

      -- Verificar round-trip
      let decodedBits = unpackBits padding packed
          decoded     = decodeBits tree (BS.length bytes) decodedBits
      if decoded == bytes
        then putStrLn "  ✓ Verificación: la decodificación es correcta."
        else putStrLn "  ✗ Error: la decodificación no coincide."
      putStrLn ""

      -- Comparar con RLE
      putStrLn "══════════════════════════════════════"
      putStrLn "  COMPARACIÓN CON RLE"
      putStrLn "══════════════════════════════════════"
      putStrLn ""
      let rleResult = rleCompress bytes
      putStrLn $ "  RLE comprimido:    " ++ show (BS.length rleResult) ++ " bytes"
      putStrLn $ "  Huffman comprimido: " ++ show (BS.length packed) ++ " bytes"
      putStrLn ""
      if BS.length rleResult > BS.length bytes
        then putStrLn "  → RLE expande este texto (no hay repeticiones consecutivas)."
        else putStrLn "  → RLE comprime este texto."
      putStrLn "  → Huffman es generalmente mejor para texto natural."
      putStrLn ""

-- ============================================================
-- Ayuda
-- ============================================================

printUsage :: IO ()
printUsage = putStrLn $ unlines
  [ ""
  , "╔══════════════════════════════════════════════════════╗"
  , "║  Compresor/Descompresor de Archivos                 ║"
  , "║  Algoritmos: Huffman + RLE                          ║"
  , "║  Práctica 4 - Programación Funcional                ║"
  , "╚══════════════════════════════════════════════════════╝"
  , ""
  , "Uso: huffman <comando> [argumentos]"
  , ""
  , "Comandos disponibles:"
  , ""
  , "  compress <entrada> <salida.huff>"
  , "      Comprimir un archivo usando codificación de Huffman."
  , ""
  , "  decompress <entrada.huff> <salida>"
  , "      Descomprimir un archivo .huff al original."
  , ""
  , "  analyze <archivo>"
  , "      Analizar las frecuencias, códigos y árbol de Huffman"
  , "      de un archivo sin comprimirlo."
  , ""
  , "  rle-compress <entrada> <salida.rle>"
  , "      Comprimir un archivo usando Run-Length Encoding."
  , ""
  , "  rle-decompress <entrada.rle> <salida>"
  , "      Descomprimir un archivo .rle al original."
  , ""
  , "  demo"
  , "      Ejecutar una demostración interactiva del algoritmo"
  , "      de Huffman con un texto de ejemplo."
  , ""
  , "Ejemplos:"
  , "  huffman compress   documento.txt documento.huff"
  , "  huffman decompress documento.huff restaurado.txt"
  , "  huffman analyze    documento.txt"
  , "  huffman demo"
  , ""
  ]
