-- ============================================================
-- Módulo: TreePrinter
-- Descripción: Visualización de árboles de Huffman en formato
--   ASCII art, mostrando la estructura del árbol, frecuencias
--   y códigos asignados a cada byte.
-- ============================================================
module TreePrinter
  ( printTree
  , printFrequencyTable
  , printCodeTable
  , treeToString
  ) where

import           Huffman (HuffTree(..), CodeTable, freq)
import qualified Data.Map.Strict as Map
import           Data.Word       (Word8)
import           Data.Char       (isPrint, chr)
import           Data.List       (sortBy)
import           Data.Ord        (Down(..))

-- ============================================================
-- Representación visual de un byte
-- ============================================================

-- | Representar un byte de forma legible
showByte :: Word8 -> String
showByte w
  | isPrint c && c /= ' ' = "'" ++ [c] ++ "'"
  | w == 0x20              = "' '"
  | w == 0x0A              = "'\\n'"
  | w == 0x0D              = "'\\r'"
  | w == 0x09              = "'\\t'"
  | otherwise              = "0x" ++ hexByte w
  where c = chr (fromIntegral w)

-- | Convertir byte a hexadecimal
hexByte :: Word8 -> String
hexByte w = [hexDigit (w `div` 16), hexDigit (w `mod` 16)]
  where
    hexDigit n
      | n < 10    = chr (fromIntegral n + 48)
      | otherwise = chr (fromIntegral n + 55)

-- ============================================================
-- Representación de bits como String
-- ============================================================

bitsToStr :: [Bool] -> String
bitsToStr = map (\b -> if b then '1' else '0')

-- ============================================================
-- Impresión del árbol en formato tree (estilo comando tree)
-- ============================================================

-- | Convertir el árbol a String para impresión
treeToString :: HuffTree -> CodeTable -> String
treeToString tree codes = unlines $
  ["", "╔══════════════════════════════════════╗"
  ,    "║      ÁRBOL DE HUFFMAN               ║"
  ,    "╚══════════════════════════════════════╝"
  , ""
  , "  Frecuencia total: " ++ show (freq tree)
  , ""
  ] ++ treeLines tree codes [] True

-- | Generar líneas del árbol con indentación
treeLines :: HuffTree -> CodeTable -> [Bool] -> Bool -> [String]
treeLines (Leaf f b) codes ancestry isLast =
  let prefix  = ancestryPrefix ancestry isLast
      connector = if isLast then "└── " else "├── "
      code    = case Map.lookup b codes of
                  Just c  -> bitsToStr c
                  Nothing -> "?"
      label   = showByte b ++ "  freq=" ++ show f ++ "  código=" ++ code
  in  [prefix ++ connector ++ "🍃 " ++ label]

treeLines (Branch f l r) codes ancestry isLast =
  let prefix    = ancestryPrefix ancestry isLast
      connector = if isLast then "└── " else "├── "
      label     = "⬡ (freq=" ++ show f ++ ")"
      thisLine  = prefix ++ connector ++ label
      newAnc    = ancestry ++ [isLast]
      leftLines  = treeLines l codes newAnc False
      rightLines = treeLines r codes newAnc True
  in  thisLine : leftLines ++ rightLines

-- | Generar el prefijo de indentación basado en la ancestría
ancestryPrefix :: [Bool] -> Bool -> String
ancestryPrefix ancestry _ = concatMap (\wasLast ->
  if wasLast then "    " else "│   ") ancestry

-- | Imprimir el árbol de Huffman por pantalla
printTree :: HuffTree -> CodeTable -> IO ()
printTree tree codes = putStr $ treeToString tree codes

-- ============================================================
-- Tabla de frecuencias
-- ============================================================

-- | Imprimir tabla de frecuencias ordenada de mayor a menor
printFrequencyTable :: Map.Map Word8 Int -> IO ()
printFrequencyTable freqs = do
  putStrLn ""
  putStrLn "╔══════════════════════════════════════╗"
  putStrLn "║      TABLA DE FRECUENCIAS            ║"
  putStrLn "╚══════════════════════════════════════╝"
  putStrLn ""
  putStrLn $ padRight 10 "Byte" ++ padRight 12 "Frecuencia" ++ "Porcentaje"
  putStrLn $ replicate 36 '─'
  let total   = sum $ Map.elems freqs
      sorted  = sortBy (\(_,a) (_,b) -> compare (Down a) (Down b))
                       (Map.toList freqs)
  mapM_ (\(b, f) ->
    let pct = (fromIntegral f / fromIntegral total * 100) :: Double
        pctStr = take 5 (show pct) ++ "%"
    in  putStrLn $ padRight 10 (showByte b) ++
                   padRight 12 (show f) ++ pctStr
    ) sorted
  putStrLn $ replicate 36 '─'
  putStrLn $ padRight 10 "TOTAL" ++ show total
  putStrLn ""

-- ============================================================
-- Tabla de códigos
-- ============================================================

-- | Imprimir la tabla de códigos Huffman
printCodeTable :: CodeTable -> IO ()
printCodeTable codes = do
  putStrLn ""
  putStrLn "╔══════════════════════════════════════╗"
  putStrLn "║      TABLA DE CÓDIGOS HUFFMAN        ║"
  putStrLn "╚══════════════════════════════════════╝"
  putStrLn ""
  putStrLn $ padRight 10 "Byte" ++ padRight 8 "Bits" ++ "Código"
  putStrLn $ replicate 40 '─'
  let sorted = sortBy (\(_,a) (_,b) -> compare (length a) (length b))
                      (Map.toList codes)
  mapM_ (\(b, code) ->
    putStrLn $ padRight 10 (showByte b) ++
               padRight 8 (show (length code)) ++
               bitsToStr code
    ) sorted
  putStrLn ""

-- ============================================================
-- Utilidades
-- ============================================================

padRight :: Int -> String -> String
padRight n s = s ++ replicate (max 0 (n - length s)) ' '
