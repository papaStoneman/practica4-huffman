
--Main del algoritmo, simplemente recibe los arguemtos y llama a las funciones 
--que vienen de los otros modulos. Si no le das argumentos, te muestra una 
--función de ayuda que te explica como usarlo.

module Main where

import System.Environment (getArgs)
import System.IO (hSetEncoding, stdout, stderr, utf8)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import Data.Char (ord)

import Huffman
import TreePrinter
import RLE

main :: IO ()
main = do
  hSetEncoding stdout utf8-- esto es porque en windows no se ven bien los caracteres especiales.
  hSetEncoding stderr utf8

  argumentos <- getArgs
  case argumentos of
    ["compress",entrada, salida] -> comprimirArchivo entrada salida >>= putStr
    ["decompress",entrada, salida] -> descomprimirArchivo entrada salida >>= putStr
    ["analyze",ruta]-> analizarArchivo ruta
    ["rle-compress",entrada, salida] -> rleComprimirArchivo entrada salida >>= putStr
    ["rle-decompress",entrada, salida] -> rleDescomprimirArchivo entrada salida >>= putStr
    ["demo"]-> ejecutarDemo
    _ -> imprimirUso

-- Muestra frecuencias, árbol y códigos
analizarArchivo :: FilePath -> IO ()
analizarArchivo ruta = do
  entrada <- BS.readFile ruta
  if BS.null entrada
    then putStrLn "El archivo está vacío."
    else do
      let frecuencias = contarFrecuencias entrada
      case construirArbol frecuencias of
        Nothing -> putStrLn "No se pudo construir el árbol."
        Just arbol -> do
          let codigos = generarCodigos arbol
          putStrLn $ "Archivo: " ++ ruta
          putStrLn $ "Tamaño: " ++ show (BS.length entrada) ++ " bytes"
          imprimirTablaFrecuencias frecuencias
          imprimirTablaCodigos codigos
          imprimirArbol arbol codigos

          let bitsOriginales = BS.length entrada * 8
          --Sumamos la frecuencia por la longitud del codigo que tiene cada byte para más o menos calcular cuanto ocuparía.
              bitsComprimidos = sum [ f * length c
                                    | (b, c) <- Map.toList codigos
                                    , let f = frecuencias Map.! b
                                    ]
          --calculamos el tamaño en bits del arbol
          --esto lo hacemos para saber más o menos cuanto va a ocupar todo.
              costeArbol = BS.length (serializarArbol arbol) * 8
              totalComprimido = bitsComprimidos + costeArbol + 13 * 8
              ahorro = (1.0 - fromIntegral totalComprimido
                             / fromIntegral bitsOriginales) * 100 :: Double
          putStrLn ""
          putStrLn "Analisis de compresion:"
          putStrLn $ "  Bits originales: " ++ show bitsOriginales
          putStrLn $ "  Bits comprimidos: " ++ show bitsComprimidos
          putStrLn $ "  Coste del arbol: " ++ show costeArbol ++ " bits"
          putStrLn $ "  Coste cabecera: " ++ show (13 * 8) ++ " bits"
          putStrLn $ "  Ahorro estimado: " ++ show ahorro ++ "%"
          putStrLn ""

--esto es simplemente una demo para ver que funciona.
ejecutarDemo :: IO ()
ejecutarDemo = do
  putStrLn ""
  putStrLn "Demostracion del algoritmo de Huffman"
  putStrLn ""

  let texto = "En un lugar de la Mancha, de cuyo nombre no quiero acordarme"
  putStrLn $ "Texto de ejemplo: \"" ++ texto ++ "\""
  putStrLn $ "Longitud: " ++ show (length texto) ++ " caracteres"
  putStrLn ""
-- pasamos los chars a números y luego los pasamos a word8
  let bytes = BS.pack $ map (fromIntegral . ord) texto
      frecuencias = contarFrecuencias bytes

  imprimirTablaFrecuencias frecuencias

  case construirArbol frecuencias of
    Nothing -> putStrLn "Error: no se pudo construir el árbol."
    Just arbol -> do
      let codigos = generarCodigos arbol
      imprimirTablaCodigos codigos
      imprimirArbol arbol codigos

      let bits = codificarBits codigos bytes
          (relleno, empaquetado) = empaquetarBits bits
      putStrLn "Resultado de la codificacion:"
      putStrLn $ " Bits totales: " ++ show (length bits)
      putStrLn $ " Bytes originales: " ++ show (BS.length bytes)
      putStrLn $ " Bytes codificados: " ++ show (BS.length empaquetado)
      putStrLn $ " Bits de relleno: " ++ show relleno
      putStrLn ""

      let bitsDecodificados = desempaquetarBits relleno empaquetado
          decodificado      = decodificarBits arbol (BS.length bytes) bitsDecodificados
      if decodificado == bytes
        then putStrLn "Verificacion correcta."
        else putStrLn "Error: la decodificacion no coincide."
      putStrLn ""

      putStrLn "Comparacion con RLE:"
      let resultadoRle = rleComprimir bytes
      putStrLn $ "  RLE:    " ++ show (BS.length resultadoRle) ++ " bytes"
      putStrLn $ "  Huffman: " ++ show (BS.length empaquetado) ++ " bytes"
      putStrLn ""

--Esto está por si te equivocas poniendo los comandos o se te olvidan. No hace nada en especial.
imprimirUso :: IO ()
imprimirUso = putStrLn $ unlines
  [ "Uso: huffman <comando> [argumentos]"
  , ""
  , "  compress   <entrada> <salida.huff>"
  , "  decompress <entrada.huff> <salida>"
  , "  analyze    <archivo>"
  , "  rle-compress   <entrada> <salida.rle>"
  , "  rle-decompress <entrada.rle> <salida>"
  , "  demo"
  ]
