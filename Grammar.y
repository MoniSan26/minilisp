{
module Grammar where

import Data.Char
}

%name parse
%tokentype { Token }
%error { parseError }

--Definimos la lista de tokens
 %token
      var      { TokenId $$ }        --1.Símbolos terminales
      int      { TokenNum $$ }
      bool     { TokenBool $$ }
      '+'      { TokenAdd }          --2.Operadores Varíadicos
      '-'      { TokenSub }
      '*'      { TokenMul }          --3.Nuevos Operadores
      '/'      { TokenDiv }
      "add1"   { TokenInc }
      "sub1"   { TokenDec }
      "sqrt"   { TokenSqrt }
      "expt"   { TokenExpt }
      "not"    { TokenNot }
      "=="     { TokenEqual }        --4.Comparaciones
      '<'      { TokenLess }
      '>'      { TokenGreater }
      ">="     { TokenGreaterEq }
      "<="     { TokenLessEq }
      "!="     { TokenNotEqual }
      "pair"   { TokenPair }
      "fst"    { TokenFst }
      "snd"    { TokenSnd }
      '('      { TokenPA }
      ')'      { TokenPC }
      ','      { TokenComa }
      let      { TokenLet }          --5.Asignaciones
      letrec   { TokenLetRec }
      "let*"   { TokenLetAst }
      if       { TokenIf }           --6.Condicionales
      if0      { TokenIf0 }
      cond     { TokenCond }
      else     { TokenElse }
      "cons"   { TokenCons }         --7.Listas
      "nil"    { TokenNil }
      '['      { TokenCA }
      ']'      { TokenCC }
      head     { TokenHead }
      tail     { TokenTail }
      lambda   { TokenLambda }       --8.Funciones
%%

--Definimos los bindings para los árboles de sintaxis abstracta con azúcar
SASA : var                                                  { IdS $1 }
    | int                                                   { NumS  $1 }
    | bool                                                  { BoolS $1 }
    | '(' '+' SASA SASAVariadico ')'                        { reduce AddS $3 $4 }
    | '(' '-' SASA SASAVariadico ')'                        { reduce SubS $3 $4 }
    | '(' '*' SASA SASAVariadico ')'                        { reduce MulS $3 $4 }
    | '(' '/' SASA SASAVariadico ')'                        { reduce DivS $3 $4 }
    | '(' "add1" SASA ')'                                   { IncS  $3 }
    | '(' "sub1" SASA ')'                                   { DecS  $3 }
    | '(' "sqrt" SASA ')'                                   { SqrtS $3 }
    | '(' "expt" SASA SASA ')'                              { ExptS $3 $4 }
    | '(' "not" SASA ')'                                    { NotS  $3 }
    | '(' "==" SASA SASAVariadico ')'                       { reduceB EqualS $3 $4 }
    | '(' '<' SASA SASAVariadico ')'                        { reduceB LessS $3 $4 }
    | '(' '>' SASA SASAVariadico ')'                        { reduceB GreaterS $3 $4 }
    | '(' ">=" SASA SASAVariadico ')'                       { reduceB GreaterEqS $3 $4 }
    | '(' "<=" SASA SASAVariadico ')'                       { reduceB LessEqS $3 $4 }
    | '(' "!=" SASA SASAVariadico ')'                       { reduceB NotEqualS $3 $4 }
    | '(' "pair" SASA SASA ')'                              { PairS $3 $4 } --Par núcleo
    | '(' SASA ',' SASA ')'                                 { PairS $2 $4 } --Par azucarado
    | '(' "fst" SASA ')'                                    { FstS $3 }
    | '(' "snd" SASA ')'                                    { SndS $3 }
    | '(' let '(' LetVariadico ')' SASA ')'                 { LetS $4 $6 }
    | '(' letrec '(' LetVariadico ')' SASA ')'              { LetRecS $4 $6 }
    | '(' "let*" '(' LetVariadico ')' SASA ')'              { LetAstS $4 $6 }
    | '(' if SASA SASA SASA ')'                             { IfS $3 $4 $5 }
    | '(' if0 SASA SASA SASA ')'                            { If0S $3 $4 $5 }
    | '(' cond '[' CondSASA ']' '[' else SASA ']' ')'       { CondS $4 $8 }
    | "nil"                                                 { NilS }        --Lista vacía núcleo
    | '(' "cons" SASA SASA ')'                              { ConsS $3 $4 } --Lista núcleo
    | '[' ']'                                               { ListS [] }    --Lista vacía azucarada
    | '[' ListaSASA ']'                                     { ListS $2 }    --Lista azucarada
    | '(' head SASA ')'                                     { HeadS $3 }
    | '(' tail SASA ')'                                     { TailS $3 }
    | '(' lambda '(' VarVariadico ')' SASA ')'              { FunS $4 $6 }
    | '(' SASA SASA ')'                                     { AppS $2 $3 }

SASAVariadico : SASA SASAVariadico               { $1 : $2 } --Lista de SASA
             | SASA                              { [$1] }

ListaSASA : SASA ',' ListaSASA                   { $1 : $3 } --Lista de SASA con coma
         | SASA                                  { [$1] }

VarVariadico : var VarVariadico               { $1 : $2 } --Lista de var
             | var                            { [$1] }

LetVariadico : '(' var SASA ')' LetVariadico   { ($2, $3) : $5 } --Lista de tuplas de var y SASA
             | '(' var SASA ')'                { [($2, $3)] }
             | var SASA LetVariadico           { ($1, $2) : $3 }     -- Sin paréntesis
             | var SASA                        { [($1, $2)] }        -- Sin paréntesis

CondSASA : SASA SASA CondSASA                   { ($1, $2) : $3 } --Lista de tuplas de SASA
        | SASA SASA                             { [($1, $2)] }

{
parseError :: [Token] -> a
parseError _ = error "Parse error"

-- Declaramos los arboles de sintaxis abstracta azucarados
data SASA = IdS          String
          | NumS         Int
          | BoolS        Bool
          | AddS         SASA SASA
          | SubS         SASA SASA
          | MulS         SASA SASA
          | DivS         SASA SASA
          | IncS         SASA
          | DecS         SASA
          | SqrtS        SASA
          | ExptS        SASA SASA
          | NotS         SASA
          | AndS         SASA SASA
          | EqualS       SASA SASA
          | LessS        SASA SASA
          | GreaterS     SASA SASA
          | GreaterEqS   SASA SASA
          | LessEqS      SASA SASA
          | NotEqualS    SASA SASA
          | PairS        SASA SASA
          | FstS         SASA
          | SndS         SASA
          | LetS         [(String, SASA)] SASA
          | LetRecS      [(String, SASA)] SASA
          | LetAstS      [(String, SASA)] SASA
          | IfS          SASA SASA SASA
          | If0S         SASA SASA SASA
          | CondS        [(SASA, SASA)] SASA
          | ListS        [SASA]
          | NilS
          | ConsS        SASA SASA
          | HeadS        SASA
          | TailS        SASA
          | FunS         [String] SASA
          | AppS         SASA SASA
          deriving(Show)

--Definimos el tipo de dato para los Tokens
data Token = TokenId String
           | TokenNum Int
           | TokenBool Bool
           | TokenAdd
           | TokenSub
           | TokenMul
           | TokenDiv
           | TokenInc
           | TokenDec
           | TokenSqrt
           | TokenExpt
           | TokenNot
           | TokenEqual
           | TokenLess
           | TokenGreater
           | TokenGreaterEq
           | TokenLessEq
           | TokenNotEqual
           | TokenPair
           | TokenFst
           | TokenSnd
           | TokenPA
           | TokenPC
           | TokenComa
           | TokenLet
           | TokenLetRec
           | TokenLetAst
           | TokenIf
           | TokenIf0
           | TokenCond
           | TokenElse
           | TokenCons
           | TokenNil
           | TokenCA
           | TokenCC
           | TokenHead
           | TokenTail
           | TokenLambda
           deriving(Show)

--Función para procesar la entrada del usuario, analizador léxico
lexer :: String -> [Token]
lexer [] = []
lexer (' ' : xs) = lexer xs
lexer ('(' : xs) = TokenPA:(lexer xs)
lexer (')' : xs) = TokenPC:(lexer xs)
lexer ('[' : xs) = TokenCA:(lexer xs)
lexer (']' : xs) = TokenCC:(lexer xs)
lexer (',' : xs) = TokenComa:(lexer xs)
lexer ('+' : xs) = TokenAdd:(lexer xs)
-- Números negativos: si vemos '-' y luego un dígito, es un literal numérico
lexer ('-' : x : xs)
    | isDigit x = lexNum ('-' : x : xs)
lexer ('-' : xs) = TokenSub:(lexer xs)
lexer ('*' : xs) = TokenMul:(lexer xs)
lexer ('/' : xs) = TokenDiv:(lexer xs)
lexer ('a' : 'd' : 'd' : '1' : xs) = TokenInc:(lexer xs)
lexer ('s' : 'u' : 'b' : '1' : xs) = TokenDec:(lexer xs)
lexer ('s' : 'q' : 'r' : 't' : xs) = TokenSqrt:(lexer xs)
lexer ('e' : 'x' : 'p' : 't' : xs) = TokenExpt:(lexer xs)
lexer ('#':'t':xs) = (TokenBool True):(lexer xs)
lexer ('#':'f':xs) = (TokenBool False):(lexer xs)
lexer ('n':'o':'t':xs) = (TokenNot):(lexer xs)
lexer ('=':'=':xs) = (TokenEqual):(lexer xs)
lexer ('<':'=':xs) = (TokenLessEq):(lexer xs)
lexer ('<':xs) = (TokenLess):(lexer xs)
lexer ('>':'=':xs) = (TokenGreaterEq):(lexer xs)
lexer ('>':xs) = (TokenGreater):(lexer xs)
lexer ('!':'=':xs) = (TokenNotEqual):(lexer xs)
lexer ('p':'a':'i':'r':xs) = (TokenPair):(lexer xs)
lexer ('f':'s':'t':xs) = (TokenFst):(lexer xs)
lexer ('s':'n':'d':xs) = (TokenSnd):(lexer xs)
lexer ('l':'e':'t':'*':xs) = TokenLetAst:(lexer xs)
lexer ('l':'e':'t':'r':'e':'c':xs) = TokenLetRec:(lexer xs)
lexer ('l':'e':'t':xs) = TokenLet:(lexer xs)
lexer ('i':'f':'0':xs) = TokenIf0:(lexer xs)
lexer ('i':'f':xs) = TokenIf:(lexer xs)
lexer ('c':'o':'n':'s':xs) = TokenCons:(lexer xs)
lexer ('n':'i':'l':xs) = TokenNil:(lexer xs)
lexer ('c':'o':'n':'d':xs) = TokenCond:(lexer xs)
lexer ('e':'l':'s':'e':xs) = TokenElse:(lexer xs)
lexer ('h':'e':'a':'d':xs) = TokenHead:(lexer xs)
lexer ('t':'a':'i':'l':xs) = TokenTail:(lexer xs)
lexer ('l':'a':'m':'b':'d':'a':xs) = TokenLambda:(lexer xs)
lexer (x:xs)
    | isDigit x = lexNum (x:xs)       
    | isAlpha x = lexAlph (x:xs)

--Función para reducir los operadores varíadicos aritméticos
reduce :: (SASA -> SASA -> SASA) -> SASA -> [SASA] -> SASA
reduce operador primero []     = primero
reduce operador primero (x:xs) = reduce operador (operador primero x) xs

--Función para reducir los operadores varíadicos de comparación
reduceB :: (SASA -> SASA -> SASA) -> SASA -> [SASA] -> SASA
reduceB operador primero [] = primero
reduceB operador primero [resto] = operador primero resto
reduceB operador primero (resto:x:xs) = AndS (operador primero resto) (reduceB operador resto (x :xs))

--Función para procesar los valores numéricos
lexNum :: String -> [Token]
lexNum ('-' : cs) = TokenNum (read ('-' : num)) : lexer rest -- caso número negativo
    where (num, rest) = span isDigit cs
lexNum cs = TokenNum (read num) : lexer rest -- caso número positivo
    where (num, rest) = span isDigit cs      --Span revisa cada elem mientras cumpla una propiedad (en este caso lee un numero) cuando ya no la cumple devuelve el par(num,elResto)

--Función para procesar los valores alfanuméricos
lexAlph :: String -> [Token]
lexAlph cs = TokenId var : lexer rest
    where (var,rest) = span isAlpha cs      --Span revisa cada elem mientras cumpla una propiedad (en este caso lee un alfanumérico) cuando ya no la cumple devuelve el par(var,elResto)

}
