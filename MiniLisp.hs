module Main where

import Grammar 
import Desugar 
import SSInterp
import Control.Exception (catch, SomeException)

combinadorZ :: String
combinadorZ =
  "(lambda (f)                                   \
  \  ((lambda (x)                                \
  \      (f (lambda (v) ((x x) v))))             \
  \   (lambda (x)                                \
  \      (f (lambda (v) ((x x) v))))))"

z :: ASAValue
z =
  let sasa = parse (lexer combinadorZ)  -- SASA
      asa  = desugar sasa               -- ASA
  in interp (desugarV asa) []           -- ASAValues evaluado en []

-- Ambiente inicial: ligamos Z
prelude :: Env
prelude = [("Z", z)]

-- | 1. sumN
--   Definición de una función recursiva que calcula
--   la suma de los primeros n números naturales.
--
--   Expresión MiniLisp:
--     (letrec ((sum (lambda (n)
--                     (if0 n
--                         0
--                         (+ n (sum (- n 1)))))))
--       sum)
--
--   Descripción:
--     - Se define una función recursiva 'sum' que recibe un argumento 'n'.
--     - Si 'n' es 0, retorna 0.
--     - En caso contrario, suma 'n' con el resultado de llamar a 'sum' sobre (n - 1).
--     - El cuerpo del letrec retorna la función 'sum'.
--
--   Ejemplo de uso:
--     > ( (sumN) 5 )
--     => 15
sumN :: String
sumN = "(letrec ((sum (lambda (n) (if0 n 0 (+ n (sum (- n 1))))))) sum)"

-- | 2. factorial
--   Definición de una función recursiva que calcula
--   el factorial de un número n.
--
--   Expresión MiniLisp:
--     (letrec ((fact (lambda (n)
--                      (if0 n
--                           1
--                           (* n (fact (- n 1)))))))
--       fact)
--
--   Descripción:
--     - Se define la función 'fact' dentro de un letrec.
--     - Si 'n' es 0, devuelve 1.
--     - En caso contrario, multiplica 'n' por (fact (n - 1)).
--     - Finalmente, retorna la función 'fact'.
--
--   Ejemplo de uso:
--     > ( (factorial) 5 )
--     => 120
factorial :: String
factorial = "(letrec ((fact (lambda (n) (if0 n 1 (* n (fact (- n 1))))))) fact)"

-- | 3. fibonacci
--   Definición de una función recursiva que calcula
--   el n-ésimo número de Fibonacci.
--
--   Expresión MiniLisp:
--     (letrec ((fib (lambda (n)
--                     (if0 n
--                          0
--                          (if0 (- n 1)
--                               1
--                               (+ (fib (- n 1))
--                                  (fib (- n 2))))))))
--       fib)
--
--   Descripción:
--     - Se define 'fib' con dos casos base:
--         n = 0 → 0
--         n = 1 → 1
--     - En los demás casos, devuelve la suma de los dos anteriores.
--     - Con letrec hacemos recursiva la función.
--
--   Ejemplo de uso:
--     > ( (fibonacci) 6 )
--     => 8
fibonacci :: String
fibonacci = "(letrec ((fib (lambda (n) (if0 n 0 (if0 (- n 1) 1 (+ (fib (- n 1)) (fib (- n 2)))))))) fib)"

-- | 4. mapFunc
--   Definición de una función que implementa 
--   el comportamiento de 'map' sobre listas.
--
--   Expresión MiniLisp:
--     (lambda (f)
--       (letrec ((mapAux (lambda (lst)
--                          (if (== lst nil)
--                              nil
--                              (cons (f (head lst))
--                                    (mapAux (tail lst)))))))
--         mapAux))
--
--   Descripción:
--     - 'mapFunc' recibe una función 'f' como parámetro.
--     - Define 'mapAux' recursiva que:
--         • Si la lista es vacía (nil), retorna nil.
--         • Si no, aplica 'f' al primer elemento (head lst),
--           y cons el resultado con la recursión sobre (tail lst).
--     - Retorna 'mapAux'.
--
--   Ejemplo de uso:
--     > (( (mapFunc) (lambda (x) (* x 2)) ) (cons 1 (cons 2 (cons 3 nil))))
--     => (2 4 6)
mapFunc :: String
mapFunc = "(lambda (f) (letrec ((mapAux (lambda (lst) (if (== lst nil) nil (cons (f (head lst)) (mapAux (tail lst))))))) mapAux))"

-- | 5. filterFunc
--   Definición  de una función que implementa 
--   el comportamiento de 'filter' sobre listas.
--
--   Expresión MiniLisp:
--     (lambda (pred)
--       (letrec ((filterAux (lambda (lst)
--                             (if (== lst nil)
--                                 nil
--                                 (if (pred (head lst))
--                                     (cons (head lst)
--                                           (filterAux (tail lst)))
--                                     (filterAux (tail lst)))))))
--         filterAux))
--
--   Descripción:
--     - 'filterFunc' recibe un predicado 'pred' como argumento.
--     - Define 'filterAux' recursiva que:
--         • Si la lista es vacía, retorna nil.
--         • Si (pred (head lst)) es verdadero, incluye el elemento.
--         • En caso contrario, lo omite y sigue con el resto de la lista.
--     - Retorna 'filterAux'.
--
--   Ejemplo de uso:
--     > (( (filterFunc) (lambda (x) (> x 2)) ) (cons 1 (cons 3 (cons 5 nil))))
--     => (3 5)
filterFunc :: String
filterFunc = "(lambda (pred) (letrec ((filterAux (lambda (lst) (if (== lst nil) nil (if (pred (head lst)) (cons (head lst) (filterAux (tail lst))) (filterAux (tail lst))))))) filterAux))"

--Función para obtener el valor a partir del ASA que regresa el intérprete
obtenerValor :: ASAValue -> String
obtenerValor (NumV n) = show n
obtenerValor (BoolV b) = if b then "#t" else "#f"
obtenerValor (ClosureV _ _ _) = "#<procedure>"
obtenerValor (PairV a b) = "(" ++ obtenerValor a ++ ", " ++ obtenerValor b ++ ")"
obtenerValor l@(ConsV _ _) = "[" ++ obtenerElementos l ++ "]"
obtenerValor NilV = ""
obtenerValor (ErrorV msg) = msg

-- Función auxiliar para concatenar elementos de la lista
obtenerElementos :: ASAValue -> String
obtenerElementos NilV = ""
obtenerElementos (ConsV x NilV) = obtenerValor x
obtenerElementos (ConsV x xs) = obtenerValor x ++ ", " ++ obtenerElementos xs
obtenerElementos other = obtenerValor other

repl :: IO ()
repl = do
  putStr "> "
  input <- getLine
  if input == "(exit)"
    then putStrLn "Bye."
    else do
      catch
        (putStrLn $ obtenerValor (interp (desugarV (desugar (parse (lexer input)))) prelude))
        handler
      repl

-- Función main. Da la bienvenida al usuario y ejecuta el loop.
run =
  do
    putStrLn "MiniLisp. Bienvenidx. Ingresa una expresión."
    repl

main :: IO()
main = run

handler :: SomeException -> IO ()
handler e = putStrLn $ "\nError durante la ejecución: " ++ show e

test x = putStrLn $ obtenerValor (interp (desugarV (desugar (parse (lexer x)))) prelude)

-- Números y booleanos
test1 = test "42"                 -- debería devolver 42
test2 = test "#t"                 -- debería devolver True
test3 = test "#f"                 -- debería devolver False

-- Lookup de variable
test4 = interp (IdV "x") [("x", NumV 10)]       -- NumV 10
test5 = interp (IdV "y") []                     -- Error por variable no encontrada

-- Suma  
testAdd1 = test "(+ 3 4)"       -- 7
testAdd2 = test "(+ 3 (+ 2 5))" -- 10

-- Incremento
testIncremento1 = test "(add1 5)"                      -- Resultado esperado: 6
testIncremento2 = test "(add1 (+ 2 4))"                -- Resultado esperado: 7

-- Decremento
testDecremento1 = test "(sub1 8)"    -- NumV 7
testDecremento2 = test "(sub1 (* 2 8))"  -- 2*8=16 → 15

-- Resta
testSub = test "(- 10 3)"                              -- Resultado esperado: 7

-- Multiplicación
testMul = test "(* 3 4)"                               -- Resultado esperado: 12

-- División
testDiv1 = test "(/ 12 4)"                             -- Resultado esperado: 3
testDiv2 = test "(/ 12 0)"                             -- Error: Divisor invalido

-- Potencia
testExpt = test "(expt 2 3)"                           -- Resultado esperado: 8

-- Raíz cuadrada
testSqrt = test "(sqrt 16)"                            -- Resultado esperado: 4

-- Comparación
testEqual = test "(== 5 5)"                            -- Resultado esperado: #t
testLess = test "(< 3 4)"                              -- Resultado esperado: #t
testGreater = test "(> 10 5)"                          -- Resultado esperado: #t
testLessEqual1 = test "(<= 4 5)"                     -- BoolV True
testLessEqual2 = test "(<= 6 1)"                     -- BoolV False
testLessEqual3 = test "(<= 2 2)"                     -- BoolV True
testGreaterEqual1 = test "(>= 1 7)"                  -- BoolV False
testGreaterEqual2 = test "(>= 9 8)"                  -- BoolV True
testGreaterEqual3 = test "(>= 3 3)"                  -- BoolV True
testNotEqual1 = test "(!= 3 1)"                      -- BoolV True
testNotEqual2 = test "(!= 8 8)"                      -- BoolV False

-- Pairs
testPair = test "(pair 1 2)"                           -- Resultado esperado: (1, 2)
testFst = test "(fst (pair 1 2))"                      -- Resultado esperado: 1
testSnd = test "(snd (pair 1 2))"                      -- Resultado esperado: 2

-- Lists
testNil = test "nil"                                   -- Resultado esperado: (vacío)
testCons = test "(cons 1 (cons 2 nil))"                -- Resultado esperado: [1, 2]
testHead = test "(head (cons 1 (cons 2 nil)))"         -- Resultado esperado: 1
testTail = test "(tail (cons 1 (cons 2 nil)))"         -- Resultado esperado: [2]

-- Condicionales
testIfTrue = test "(if #t 1 2)"                        -- Resultado esperado: 1
testIfFalse = test "(if #f 1 2)"                       -- Resultado esperado: 2
testIfNested = test "(if (== 1 1) 10 20)"              -- Resultado esperado: 10
testIf01 = test "(if0 0 42 99)"         -- 42
testIf02 = test "(if0 5 56 2)"          -- 2
testCond1 = test "(cond [(> 5 3) 1] [else 0])"        -- 1
testCond2 = test "(cond [(> 1 1) 8] [else 9])"        -- 9
testCond3 = test "(cond [ (> 2 5) 10 (== 3 4) 20 (< 1 9) 30 ] [ else 0 ])" -- 30


-- Lets
testLetRec = test "(letrec ((sum (lambda (n) (if0 n 0 (+ n (sum (- n 1))))))) (sum 3))" --6
testLet = test "(let ((x 3) (y (+ x 1))) (+ x y))"  -- Da error
testLet1 = test "(let ((x 3) (y 5)) (+ x y))"       -- 8
testLet2 = test "(let ((a 10) (b 20)) (* a b))"       --200
testLet3 = test "(let ((x 3) (y (+ x 1))) (+ x y))"   -- error
testLetAst = test "(let* ((x 3) (y (+ x 1))) (+ x y))"    -- 7
testLetAst1 = test "(let* ((x 3) (y (+ x 1))) (+ x y))"    -- 7
testLetAst2 = test "(let* ((a 2) (b (* a 3)) (c (+ b 4))) (+ a c))"   -- 12

-- Función simple
f1 = FunV "x" (AddV (IdV "x") (NumV 1))
testFun1 = interp f1 []                             -- Closure "x" (AddV (IdV "x") (NumV 1)) []

-- Aplicación
testApp1 = test "((lambda (x) (+ x 1)) 5)"             -- Resultado esperado: 6

-- Aplicación con expresión compleja
testApp2 = test "((lambda (x) (* x 2)) (+ 3 4))"       -- Resultado esperado: 14

-- Dividir por cero dentro de expresión compleja
testDivZero = test "(+ 1 (/ 10 0))"                    -- Error: Divisor invalido

-- Aplicación de no función
testAppError = test "(5 10)"                           -- Error: No se puede reducir mas

-- HeadV de lista vacía
testHeadEmpty = test "(head nil)"                      -- Error: Head de lista vacia

-- Tests de las 5 funciones principales
-- 1. Suma de los primeros n números naturales
testSumN = test $ "(" ++ sumN ++ " 5)"  
-- Resultado esperado: 15 (5+4+3+2+1+0)

-- 2. Factorial
testFact = test $ "(" ++ factorial ++ " 5)"  
-- Resultado esperado: 120 (5*4*3*2*1)

-- 3. Fibonacci
testFib = test $ "(" ++ fibonacci ++ " 7)"  
-- Resultado esperado: 13

-- 4. Map para listas 
testMap = test $ "((" ++ mapFunc ++ " (lambda (x) (* x 2))) [1,2,3])"  
-- Resultado esperado: [2, 4, 6]

testMap2 = test $ "((" ++ mapFunc ++ " (lambda (x) (+ x 10))) [5,10,15])"  
-- Resultado esperado: [15, 20, 25]

testMap3 = test $ "((" ++ mapFunc ++ " (lambda (x) (* x x))) [2,3,4])"  
-- Resultado esperado: [4, 9, 16]

-- 5. Filter para listas 
testFilter = test $ "((" ++ filterFunc ++ " (lambda (x) (> x 2))) [1,2,3,4,5])"  
-- Resultado esperado: [3, 4, 5]

testFilter2 = test $ "((" ++ filterFunc ++ " (lambda (x) (== x 10))) [5,10,15,10,20])"  
-- Resultado esperado: [10, 10]

testFilter3 = test $ "((" ++ filterFunc ++ " (lambda (x) (< x 5))) [1,6,2,7,3,8,4])"  
-- Resultado esperado: [1, 2, 3, 4]


-- Función auxiliar para ejecutar un test y mostrar resultado
runTest :: String -> IO () -> IO ()
runTest nombre test = do
  putStr $ nombre ++ ": "
  test
  
-- Función para ejecutar todas las pruebas
runAllTests :: IO ()
runAllTests = do
  putStrLn "\n========== TESTS BÁSICOS =========="
  putStrLn "\n--- Números y Booleanos ---"
  runTest "test1" $ test1
  runTest "test2" $ test2
  runTest "test3" $ test3
  
  putStrLn "\n--- Lookup de variables ---"
  runTest "test4" $ print test4
  putStrLn "\n--- Tests que DEBEN dar error ---"
  putStrLn "test5 (debe dar error - variable no encontrada):"
  catch (print test5) (\e -> putStrLn $ "  ✓ Error esperado: " ++ show (e :: SomeException))
  
  putStrLn "\n--- Operaciones Aritméticas ---"
  runTest "testAdd1" $ testAdd1
  runTest "testAdd2" $ testAdd2
  runTest "testSub" $ testSub
  runTest "testMul" $ testMul
  runTest "testDiv1" $ testDiv1
  runTest "testExpt" $ testExpt
  runTest "testSqrt" $ testSqrt
  
  putStrLn "\n--- Incremento/Decremento ---"
  runTest "testIncremento1" testIncremento1
  runTest "testIncremento2" testIncremento2
  runTest "testDecremento1" testDecremento1
  runTest "testDecremento2" testDecremento2
  
  putStrLn "\n--- Comparaciones ---"
  runTest "testEqual" $ testEqual
  runTest "testLess" $ testLess
  runTest "testGreater" $ testGreater
  runTest "testLessEqual1" testLessEqual1
  runTest "testLessEqual2" testLessEqual2
  runTest "testLessEqual3" testLessEqual3
  runTest "testGreaterEqual1" testGreaterEqual1
  runTest "testGreaterEqual2" testGreaterEqual2
  runTest "testGreaterEqual3" testGreaterEqual3
  runTest "testNotEqual1" testNotEqual1
  runTest "testNotEqual2" testNotEqual2
  
  putStrLn "\n--- Pairs ---"
  runTest "testPair" $ testPair
  runTest "testFst" $ testFst
  runTest "testSnd" $ testSnd
  
  putStrLn "\n--- Listas ---"
  runTest "testNil" $ testNil
  runTest "testCons" $ testCons
  runTest "testHead" $ testHead
  runTest "testTail" $ testTail
  
  putStrLn "\n--- Condicionales ---"
  runTest "testIfTrue" $ testIfTrue
  runTest "testIfFalse" $ testIfFalse
  runTest "testIfNested" $ testIfNested
  runTest "testIf01" testIf01
  runTest "testIf02" testIf02
  runTest "testCond1" testCond1
  runTest "testCond2" testCond2
  runTest "testCond3" testCond3
  
  putStrLn "\n--- Let y Let* ---"
  runTest "testLet1" testLet1
  runTest "testLet2" testLet2
  runTest "testLetAst" testLetAst
  runTest "testLetAst1" testLetAst1
  runTest "testLetAst2" testLetAst2
  runTest "testLetRec" testLetRec
  putStrLn "\n--- Tests que DEBEN dar error ---"
  putStrLn "testLet y testLet3 (debe dar error - variable no definida en let):"
  catch testLet (\e -> putStrLn $ "  ✓ testLet error esperado: " ++ show (e :: SomeException))
  catch testLet3 (\e -> putStrLn $ "  ✓ testLet3 error esperado: " ++ show (e :: SomeException))
  
  putStrLn "\n--- Funciones ---"
  runTest "testFun1" $ print testFun1
  runTest "testApp1" $ testApp1
  runTest "testApp2" $ testApp2
  
  putStrLn "\n========== TESTS DE LAS 5 FUNCIONES PRINCIPALES =========="
  putStrLn "\n--- 1. Suma de primeros n naturales ---"
  runTest "testSumN" testSumN
  
  putStrLn "\n--- 2. Factorial ---"
  runTest "testFact" testFact
  
  putStrLn "\n--- 3. Fibonacci ---"
  runTest "testFib" testFib
  
  putStrLn "\n--- 4. Map para listas ---"
  runTest "testMap" testMap
  runTest "testMap2" testMap2
  runTest "testMap3" testMap3
  
  putStrLn "\n--- 5. Filter para listas ---"
  runTest "testFilter" testFilter
  runTest "testFilter2" testFilter2
  runTest "testFilter3" testFilter3
  
  putStrLn "\n========== TESTS DE MANEJO DE ERRORES =========="
  putStrLn "--- Errores controlados (deben mostrar mensajes de error) ---"
  runTest "testDivZero" $ testDivZero
  runTest "testDiv2 (división por cero)" $ testDiv2
  runTest "testHeadEmpty" $ testHeadEmpty
  runTest "testAppError" $ testAppError
  
  putStrLn "\n========== TODOS LOS TESTS COMPLETADOS =========="