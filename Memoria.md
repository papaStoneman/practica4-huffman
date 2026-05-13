# Práctica 4 - Programación Funcional
## Compresión y Descompresión de Archivos en Haskell
### Algoritmos de Huffman y Run-Length Encoding

---

## 1. Introducción

Esta práctica implementa un **compresor y descompresor de archivos** en Haskell utilizando dos algoritmos clásicos de compresión sin pérdida:

1. **Codificación de Huffman**: Algoritmo óptimo de codificación por prefijos basado en la frecuencia de aparición de cada byte.
2. **Run-Length Encoding (RLE)**: Algoritmo que explota las repeticiones consecutivas del mismo byte.

El programa permite comprimir cualquier archivo binario, generar un archivo comprimido que incluye el diccionario necesario para su descompresión, y restaurar el archivo original sin pérdida de información. Además, ofrece herramientas de análisis y visualización del árbol de Huffman.

---

## 2. Fundamentos Teóricos

### 2.1 Algoritmo de Huffman

La codificación de Huffman (David Huffman, 1952) es un algoritmo de compresión sin pérdida que asigna códigos binarios de longitud variable a los símbolos de un alfabeto, de forma que los símbolos más frecuentes reciben códigos más cortos.

#### Pasos del algoritmo:

1. **Análisis de frecuencias**: Se recorre el archivo contando las ocurrencias de cada byte (0-255).
2. **Construcción del árbol**: Se crea un bosque de nodos hoja (uno por byte único) y se fusionan iterativamente los dos nodos de menor frecuencia hasta obtener un único árbol.
3. **Generación de códigos**: Se recorre el árbol asignando `0` al hijo izquierdo y `1` al hijo derecho, formando el código de cada byte.
4. **Codificación**: Cada byte del archivo se reemplaza por su código binario.
5. **Empaquetado**: Los bits resultantes se agrupan en bytes para almacenamiento.

#### Propiedades:

- **Código de prefijo**: Ningún código es prefijo de otro, lo que permite decodificación unívoca.
- **Optimalidad**: Para una distribución de frecuencias dada, Huffman produce la codificación de prefijos más corta posible.
- **Compresión sin pérdida**: El archivo original se puede restaurar exactamente.

### 2.2 Run-Length Encoding (RLE)

RLE codifica secuencias de bytes idénticos consecutivos como pares `(byte, longitud)`. Es especialmente eficaz para:

- Imágenes con grandes áreas de color uniforme
- Archivos con patrones repetitivos
- Datos de sensores con lecturas constantes

#### Formato: `[byte_valor] [count]`
Cada par ocupa 2 bytes. Repeticiones mayores de 255 se codifican con múltiples pares.

---

## 3. Arquitectura del Programa

### 3.1 Estructura de Módulos

```
practica4 PF/
├── Huffman.hs       # Módulo principal: tipos, árbol, codificación, E/S
├── TreePrinter.hs   # Visualización ASCII del árbol y tablas
├── RLE.hs           # Algoritmo Run-Length Encoding
├── Main.hs          # Interfaz de línea de comandos
├── examples/        # Archivos de ejemplo para pruebas
│   ├── quijote.txt
│   ├── repeticiones.txt
│   └── simple.txt
└── Memoria.md       # Este documento
```

### 3.2 Tipos de Datos Principales

```haskell
-- Árbol de Huffman
data HuffTree
  = Leaf   !Int !Word8           -- Hoja: frecuencia y valor del byte
  | Branch !Int HuffTree HuffTree -- Rama: frecuencia, izquierda, derecha

-- Tabla de códigos
type CodeTable = Map.Map Word8 [Bool]  -- Byte → secuencia de bits
```

El tipo `HuffTree` es un **tipo algebraico recursivo**, aprovechando una de las características más potentes de Haskell. Los campos con `!` usan evaluación estricta para mejorar el rendimiento.

### 3.3 Formato del Archivo Comprimido (.huff)

```
Offset   Tamaño   Contenido
──────   ──────   ─────────────────────────────
0        4 bytes  Número mágico: "HUFF" (0x48 0x55 0x46 0x46)
4        4 bytes  Tamaño original del archivo (Word32, big-endian)
8        1 byte   Número de bits de relleno en el último byte
9        4 bytes  Tamaño del árbol serializado (Word32, big-endian)
13       N bytes  Árbol de Huffman serializado
13+N     M bytes  Datos comprimidos
```

#### Serialización del árbol:
- **Hoja**: `0x00` seguido del valor del byte (2 bytes total)
- **Rama**: `0x01` seguido del subárbol izquierdo y el derecho (recursivo)

Esta serialización embebe el diccionario completo de descompresión dentro del propio archivo comprimido.

---

## 4. Implementación Detallada

### 4.1 Análisis de Frecuencias

```haskell
countFreqs :: BS.ByteString -> Map.Map Word8 Int
countFreqs = BS.foldl' (\m b -> Map.insertWith (+) b 1 m) Map.empty
```

Utiliza `foldl'` (fold estricto por la izquierda) sobre el `ByteString` para construir un `Map` de frecuencias. La evaluación estricta evita la acumulación de thunks en memoria.

### 4.2 Construcción del Árbol

```haskell
buildTree :: Map.Map Word8 Int -> Maybe HuffTree
```

Se utiliza una **lista ordenada como cola de prioridad**: en cada paso se extraen los dos nodos de menor frecuencia, se fusionan en un nodo `Branch`, y se reinsertan en la posición correcta. Este proceso se repite hasta que queda un solo nodo (la raíz del árbol).

La complejidad es O(n² log n) donde n es el número de bytes únicos (máximo 256), por lo que es eficiente en la práctica. Una alternativa sería usar un heap binario, pero para 256 elementos la diferencia es despreciable.

### 4.3 Generación de Códigos

```haskell
generateCodes :: HuffTree -> CodeTable
generateCodes (Leaf _ b) = Map.singleton b [False]
generateCodes tree       = go [] tree
  where
    go prefix (Leaf _ b)     = Map.singleton b (reverse prefix)
    go prefix (Branch _ l r) = Map.union (go (False:prefix) l)
                                         (go (True:prefix)  r)
```

Recorrido recursivo del árbol acumulando el prefijo de bits. Se usa **pattern matching** para distinguir hojas de ramas, y `Map.union` para combinar los resultados de los subárboles.

### 4.4 Empaquetado de Bits

Los bits se agrupan en bytes con relleno al final:

```haskell
packBits :: [Bool] -> (Int, BS.ByteString)
```

Cada grupo de 8 bits se convierte en un `Word8` mediante desplazamientos de bits (`shiftL`) y operaciones OR (`.|.`). Se devuelve el número de bits de relleno para poder eliminarlos durante la descompresión.

### 4.5 Decodificación

```haskell
decodeBits :: HuffTree -> Int -> [Bool] -> BS.ByteString
```

Se recorre la secuencia de bits siguiendo el árbol: `False` = izquierda, `True` = derecha. Al llegar a una hoja, se emite el byte correspondiente y se vuelve a la raíz. El parámetro `origSize` garantiza que se produzcan exactamente los bytes originales.

---

## 5. Conceptos de Programación Funcional Aplicados

### 5.1 Tipos Algebraicos Recursivos
El árbol de Huffman (`HuffTree`) es un tipo de dato algebraico con dos constructores, lo que permite usar **pattern matching** exhaustivo en cada función.

### 5.2 Funciones de Orden Superior
- `foldl'` para el conteo de frecuencias
- `map` para transformar listas de frecuencias en nodos hoja
- `concatMap` para la codificación de bytes a bits
- `sortBy` con funciones de comparación como argumento

### 5.3 Inmutabilidad y Pureza
Todas las funciones del módulo `Huffman` son **puras** (sin efectos secundarios), excepto `compressFile` y `decompressFile` que realizan E/S. La separación entre lógica pura y efectos es un principio fundamental de Haskell.

### 5.4 Evaluación Perezosa
La lista de bits generada por `encodeBits` puede ser muy larga, pero gracias a la **evaluación perezosa** de Haskell, no se materializa completamente en memoria: `packBits` consume los bits a medida que se generan.

### 5.5 Composición de Funciones
El pipeline de compresión es una composición:
```
archivo → countFreqs → buildTree → generateCodes → encodeBits → packBits → archivo.huff
```

### 5.6 Maybe para Manejo de Errores
`buildTree` devuelve `Maybe HuffTree` para manejar el caso de archivo vacío de forma segura, sin excepciones.

---

## 6. Uso del Programa

### 6.1 Compilación

```bash
ghc --make -O2 -o huffman.exe Main.hs
```

### 6.2 Comandos Disponibles

| Comando | Descripción |
|---------|-------------|
| `huffman compress <entrada> <salida.huff>` | Comprimir con Huffman |
| `huffman decompress <entrada.huff> <salida>` | Descomprimir archivo .huff |
| `huffman analyze <archivo>` | Análisis de frecuencias y árbol |
| `huffman rle-compress <entrada> <salida.rle>` | Comprimir con RLE |
| `huffman rle-decompress <entrada.rle> <salida>` | Descomprimir archivo .rle |
| `huffman demo` | Demostración interactiva |

---

## 7. Ejemplos de Ejecución

### 7.1 Demostración con texto

```
$ huffman demo

Texto de ejemplo: "En un lugar de la Mancha, de cuyo nombre no quiero acordarme"
Longitud: 60 caracteres

TABLA DE FRECUENCIAS
Byte      Frecuencia  Porcentaje
' '       11          18.33%
'a'       6           10.00%
'e'       5           8.33%
...

TABLA DE CÓDIGOS HUFFMAN
Byte      Bits    Código
' '       2       00        ← El espacio, más frecuente, tiene el código más corto
'a'       3       011
'q'       7       1011111   ← Caracteres raros tienen códigos largos

RESULTADO:
  Bytes originales:  60
  Bytes codificados: 30   ← 50% de compresión
```

### 7.2 Compresión del Quijote

```
$ huffman compress quijote.txt quijote.huff

=== Compresión completada ===
Tamaño original:   891 bytes
Tamaño comprimido: 577 bytes
Ratio de compresión: 35.24%
Bytes únicos:      34
```

### 7.3 RLE con archivo repetitivo

```
$ huffman rle-compress repeticiones.txt repeticiones.rle

=== Compresión RLE completada ===
Tamaño original:   431 bytes
Tamaño comprimido: 28 bytes
Ratio de compresión: 93.50%    ← Excelente para datos repetitivos
```

### 7.4 Verificación de integridad

```
$ huffman compress archivo.txt archivo.huff
$ huffman decompress archivo.huff restaurado.txt
$ diff archivo.txt restaurado.txt
(sin diferencias → compresión sin pérdida verificada)
```

---

## 8. Comparación de Algoritmos

| Característica | Huffman | RLE |
|---------------|---------|-----|
| Tipo | Codificación por prefijos | Codificación por longitud |
| Mejor caso | Distribución desigual de frecuencias | Muchas repeticiones consecutivas |
| Peor caso | Distribución uniforme | Sin repeticiones (puede expandir) |
| Complejidad temporal | O(n log n) | O(n) |
| Overhead | Árbol serializado + cabecera | Cabecera mínima |
| Texto natural | ✓ Bueno (~35-50%) | ✗ Puede expandir |
| Imágenes BMP | ✓ Bueno | ✓ Muy bueno en zonas uniformes |
| Datos aleatorios | ✗ ~0% compresión | ✗ Expande ~100% |

---

## 9. Posibles Extensiones

1. **Huffman adaptativo**: Actualizar el árbol dinámicamente sin necesidad de dos pasadas.
2. **Compresión LZW**: Combinar con diccionario de secuencias (como en GIF/TIFF).
3. **Huffman canónico**: Representación más compacta del árbol.
4. **Paralelismo**: Dividir el archivo en bloques y comprimir en paralelo.
5. **Interfaz gráfica**: Visualización interactiva del árbol usando una librería como `gloss`.

---

## 10. Conclusiones

La implementación demuestra cómo los conceptos de programación funcional (tipos algebraicos, recursión, pattern matching, funciones puras, evaluación perezosa) se aplican naturalmente a algoritmos clásicos de compresión de datos. El resultado es un código conciso, correcto y verificable que comprime archivos de texto real con ratios superiores al 35%.

La comparación entre Huffman y RLE ilustra que no existe un algoritmo de compresión universal: cada uno es óptimo para un tipo diferente de datos, lo que motiva el uso de algoritmos combinados en compresores reales como gzip (que combina LZ77 + Huffman).

---

## 11. Bibliografía

- Huffman, D.A. (1952). "A Method for the Construction of Minimum-Redundancy Codes". *Proceedings of the IRE*.
- Bird, R. (2014). *Thinking Functionally with Haskell*. Cambridge University Press.
- Lipovača, M. (2011). *Learn You a Haskell for Great Good!*. No Starch Press.
- Documentación de GHC: https://www.haskell.org/ghc/
- Data.ByteString: https://hackage.haskell.org/package/bytestring
