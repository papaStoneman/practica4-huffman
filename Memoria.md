# Práctica 4 - Programación Funcional
## Compresión y Descompresión de Archivos en Haskell

---

## 1. Introducción

Esta práctica implementa un compresor y descompresor de archivos en Haskell usando dos algoritmos clásicos:

- **Huffman**: asigna códigos binarios más cortos a los bytes más frecuentes.
- **RLE**: codifica secuencias de bytes iguales consecutivos como pares `(byte, cantidad)`.

---

## 2. Fundamentos Teóricos

### Huffman

1. Contar frecuencias de cada byte.
2. Construir un árbol fusionando iterativamente los dos nodos de menor frecuencia.
3. Asignar `0` al hijo izquierdo y `1` al derecho para generar el código de cada byte.
4. Reemplazar cada byte por su código y empaquetar los bits en bytes.

El árbol se serializa dentro del propio archivo comprimido para poder descomprimir sin información externa.

### RLE

Codifica cada racha como `[byte][cantidad]`. Si la racha supera 255 se parte en varios pares. Es eficaz con datos muy repetitivos; en texto normal suele expandir el archivo.

---

## 3. Arquitectura

```
Main.hs          # CLI: lee argumentos y delega
Huffman.hs       # Tipos, árbol, codificación, E/S
RLE.hs           # Run-Length Encoding
TreePrinter.hs   # Visualización del árbol y tablas
```

### Formato del archivo .huff

```
[HUFF 4B][tamaño original 4B][bits relleno 1B][tamaño árbol 4B][árbol][datos]
```

---

## 4. Conceptos funcionales aplicados

- **Tipos algebraicos recursivos**: `ArbolHuff = Hoja | Rama` con pattern matching exhaustivo.
- **Funciones de orden superior**: `foldl'`, `map`, `concatMap`, `sortBy`.
- **Pureza**: toda la lógica de compresión es pura; solo las funciones de E/S tienen efectos.
- **Maybe**: `construirArbol` devuelve `Maybe ArbolHuff` para manejar el caso de archivo vacío sin excepciones.

---

## 5. Uso

```bash
ghc --make -O2 -o huffman.exe Main.hs

huffman compress   <entrada> <salida.huff>
huffman decompress <entrada.huff> <salida>
huffman analyze    <archivo>
huffman rle-compress   <entrada> <salida.rle>
huffman rle-decompress <entrada.rle> <salida>
huffman demo
```

---

## 6. Comparación de algoritmos

| | Huffman | RLE |
|---|---|---|
| Mejor caso | Distribución desigual de frecuencias | Muchas repeticiones consecutivas |
| Peor caso | Distribución uniforme (~0%) | Sin repeticiones (expande ~100%) |
| Texto natural | Bueno (~35-50%) | Malo |
| Complejidad | O(n log n) | O(n) |

---

## 7. Conclusiones

Los conceptos de programación funcional (tipos algebraicos, recursión, pattern matching, funciones puras) se aplican de forma natural a los algoritmos de compresión. La comparación entre Huffman y RLE ilustra que no existe un algoritmo universal: cada uno es óptimo para un tipo distinto de datos.
