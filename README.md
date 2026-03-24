# MiniLisp

### Integrantes:

1. Ledesma Cuevas Eduardo
2. Lopez Bernal Yeimi Lizet
3. Santana de la Rosa Mónica Guadalupe

## Características

### Menú interactivo
Un menú interactivo que permite escribir programas en la sintaxis de MiniLisp

### Casos de prueba
Casos de prueba para todas las funciones del intérprete

### Funciones de prueba
Se incluyen las siguientes funciones de prueba para demostrar la expresividad del lenguaje:

1. Suma de los primeros n números naturales.
2. Factorial
3. Fibonacci
4. Funcion map para listas
5. Funcion filter para listas

### Operadores varíadicos
Los operadores aritméticos y de comparación pueden recibir varios argumentos

### Operadores aritméticos
Incluye operades de suma, resta, multiplicación, división, add1, sub1, así como raíz cuadrada y exponente.

### Predicados sobre enteros
Se incluyen operadores de comparacion =, <, >, >=, <=, != con soporte variádico.

### Pares ordenados
Se incluye soporte para pares ordenados pair y proyecciones fst y snd.

### Asignaciones locales
Soporte para let y let* variádicos, así como letrec para definiciones recursivas haciendo uso de combinadores.

### Condicionales
Se incluyen constructores if, if0 así como expresiones cond variádicas.

### Listas
Se incluyen listas con corchetes así como su representación con operador binario cons. Operaciones head y tail.

### Funciones anónimas
Definición de funciones con múltiples parámetros, así como aplicación de funciones a sus argumentos.

## Intérprete

### Usarlo con el ejecutable
Generar el Grammar.hs usando Happy
```
happy --ghc Grammar.y
```
Compilar MiniLisp.hs y generar el ejecutable de MiniLisp
```
ghc MiniLisp.hs
```
Ejecutar el intérprete de MiniLisp
```
./MiniLisp
```

### Usarlo con GHCi
Generar el Grammar.hs usando Happy
```
happy --ghc Grammar.y
```
Cargar el módulo en GHCi
```
ghci MiniLisp.hs
```
Ejecutar la función main
```
main
```

### Hacer uso del intérprete
Para ejectuar un programa, escribir las expresiones entre paréntesis siguiendo la gramática del documento
```
(<expr>)
```
Para salir del intérprete
```
(exit)
```
Para ejecutar los test, cargarlo con GHCi
```
ghci MiniLisp.hs
```
Ejecutar la función de los tests
```
runAllTests
```