
--TreePrinter se encarga de mostrar todo el árbol del algoritmo de Huffman 
--junto con los codigos que se generan.

module TreePrinter
  ( imprimirArbol
  , imprimirTablaFrecuencias
  , imprimirTablaCodigos
  , arbolACadena
  ) where

import Huffman (ArbolHuff(..), TablaCodigos, frecuencia)
import qualified Data.Map.Strict as Map
import Data.Word (Word8)
import Data.Char (isPrint, chr)
import Data.List (sortBy)
import Data.Ord (Down(..))

--algunos bytes no se leen bien así que tenemos que poner esto.
mostrarByte :: Word8 -> String
mostrarByte w
  | isPrint c && c /= ' ' = "'" ++ [c] ++ "'"
  | w == 0x20 ="' '"
  | w == 0x0A = "'\\n'"
  | w == 0x0D = "'\\r'"
  | w == 0x09 ="'\\t'"
  | otherwise = "0x" ++ byteHex w
  where c = chr (fromIntegral w)

--Hay que pasarlos también de word8 a hexadecimal para que se puedan ver.
byteHex :: Word8-> String
byteHex w = [digitoHex (w `div` 16), digitoHex (w `mod` 16)]
  where
    digitoHex n
      | n < 10 = chr (fromIntegral n + 48)
      | otherwise = chr (fromIntegral n + 55)-- estos numeros son los offsets de la tabla ascii

--Pasamos los bits a cadena con 0 y 1.
bitsACadena :: [Bool] -> String
bitsACadena= map (\b -> if b then '1' else '0')

-- Con esto generamos el arbol de Huffman.
arbolACadena :: ArbolHuff -> TablaCodigos -> String
arbolACadena arbol codigos = unlines $
  [ "", "Arbol de Huffman (frecuencia total: " ++ show (frecuencia arbol) ++ ")"
  , ""
  ] ++ lineasArbol arbol codigos [] True

--generar líneas del árbol.
lineasArbol :: ArbolHuff -> TablaCodigos -> [Bool] -> Bool -> [String]
lineasArbol (Hoja f b) codigos ancestria esUltimo =
  let prefijo  = prefijoAntiguo ancestria esUltimo
      conector = if esUltimo then "└── " else "├── "
      codigo   = case Map.lookup b codigos of
                   Just c  -> bitsACadena c
                   Nothing -> "?"
      etiqueta = mostrarByte b ++ "  freq=" ++ show f ++ "  código=" ++ codigo
  in  [prefijo ++ conector ++ " " ++ etiqueta]

lineasArbol (Rama f l r) codigos ancestria esUltimo =
  let prefijo= prefijoAntiguo ancestria esUltimo
      conector= if esUltimo then "└── " else "├── "
      etiqueta= "⬡ (freq=" ++ show f ++ ")"
      estaLinea= prefijo ++ conector ++ etiqueta
      nuevaAnc= ancestria ++ [esUltimo]
      lineasIzq = lineasArbol l codigos nuevaAnc False
      lineasDer = lineasArbol r codigos nuevaAnc True
  in  estaLinea : lineasIzq ++ lineasDer

--esto es para que podamos poner bien los saltos y las indentaciones en el árbol.
prefijoAntiguo :: [Bool] -> Bool -> String
prefijoAntiguo ancestria _ = concatMap (\eraUltimo ->
  if eraUltimo then "    " else "│   ") ancestria

-- Imprime el árbol de Huffman.
imprimirArbol :: ArbolHuff -> TablaCodigos -> IO ()
imprimirArbol arbol codigos = putStr $ arbolACadena arbol codigos


--Imprime la tabla de frecuencias ordenada de mayor a menor.
imprimirTablaFrecuencias :: Map.Map Word8 Int -> IO ()
imprimirTablaFrecuencias frecuencias = do
  putStrLn ""
  putStrLn "Frecuencias:"
  putStrLn $ rellenarDerecha 10 "Byte" ++ rellenarDerecha 12 "Frecuencia" ++ "Porcentaje"
  putStrLn $ replicate 36 '-'
  let total = sum $ Map.elems frecuencias
      ordenados = sortBy (\(_,a) (_,b) -> compare (Down a) (Down b)) (Map.toList frecuencias)
  mapM_ (\(b, f) ->
    let porcentaje = (fromIntegral f / fromIntegral total * 100) :: Double
        strPct = take 5 (show porcentaje) ++ "%"
    in putStrLn $ rellenarDerecha 10 (mostrarByte b) ++ rellenarDerecha 12 (show f) ++ strPct
    ) ordenados
  putStrLn $ replicate 36 '-'
  putStrLn $ rellenarDerecha 10 "TOTAL" ++ show total
  putStrLn ""

-- Imprime la tabla de códigos Huffman.
--con esto podemos ver que los bytes más frecuentes son los que tienen los códigos más cortos.
imprimirTablaCodigos :: TablaCodigos -> IO ()
imprimirTablaCodigos codigos = do
  putStrLn ""
  putStrLn "Codigos Huffman:"
  putStrLn $ rellenarDerecha 10 "Byte" ++ rellenarDerecha 8 "Bits" ++ "Codigo"
  putStrLn $ replicate 40 '-'
  let ordenados = sortBy (\(_,a) (_,b) -> compare (length a) (length b))
                         (Map.toList codigos)
  mapM_ (\(b, codigo) ->
    putStrLn $ rellenarDerecha 10 (mostrarByte b) ++
               rellenarDerecha 8 (show (length codigo)) ++
               bitsACadena codigo
    ) ordenados
  putStrLn ""

--Esto es para alinear el árbol.
rellenarDerecha :: Int -> String -> String
rellenarDerecha n s = s ++ replicate (max 0 (n - length s)) ' '
--max 0 es para evitar números negativos.
