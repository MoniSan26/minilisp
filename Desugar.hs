module Desugar where
import Grammar

--Declaramos los árboles de sintaxis abstracta sin azúcar (entrada del parser)
data ASA = Id           String
         | Num          Int
         | Bool         Bool
         | Add          ASA ASA
         | Sub          ASA ASA
         | Mul          ASA ASA
         | Div          ASA ASA
         | Sqrt         ASA
         | Expt         ASA ASA
         | Not          ASA
         | And          ASA ASA
         | Equal        ASA ASA
         | Less         ASA ASA
         | Greater      ASA ASA
         | Pair         ASA ASA
         | Fst          ASA
         | Snd          ASA
         | Fun          String ASA
         | App          ASA ASA
         | Nil          
         | Cons         ASA ASA
         | Head         ASA
         | Tail         ASA
         | If           ASA ASA ASA
         | Error        String
          deriving(Show)

-- Árbol de sintaxis abstracta sin azúcar (núcleo del lenguaje)
data ASAValue = IdV           String
              | NumV          Int
              | BoolV         Bool
              | AddV          ASAValue ASAValue
              | SubV          ASAValue ASAValue
              | MulV          ASAValue ASAValue
              | DivV          ASAValue ASAValue
              | SqrtV         ASAValue
              | ExptV         ASAValue ASAValue
              | NotV          ASAValue
              | AndV          ASAValue ASAValue
              | EqualV        ASAValue ASAValue
              | LessV         ASAValue ASAValue
              | GreaterV      ASAValue ASAValue
              | PairV         ASAValue ASAValue
              | FstV          ASAValue
              | SndV          ASAValue
              | FunV          String ASAValue
              | AppV          ASAValue ASAValue
              | NilV          
              | ConsV         ASAValue ASAValue
              | HeadV         ASAValue
              | TailV         ASAValue
              | IfV           ASAValue ASAValue ASAValue
              | ClosureV      String ASAValue [(String, ASAValue)]
              | ExprV         ASAValue [(String, ASAValue)]
              | ErrorV        String
               deriving(Show)

-- Función auxiliar para Expandir Z para cada binding: Z (lambda (name) expr)
expandZ :: (String, SASA) -> ASA
expandZ (n, e) = 
  let inner = Fun "x" (App (Fun n (desugar e)) (Fun "v" (App (App (Id "x") (Id "x")) (Id "v"))))
  in App inner inner

desugar :: SASA -> ASA
desugar (NumS n)                        = Num n
desugar (BoolS b)                       = Bool b
desugar (AddS i d)                      = Add (desugar i) (desugar d)
desugar (SubS i d)                      = Sub (desugar i) (desugar d)
desugar (MulS i d)                      = Mul (desugar i) (desugar d)
desugar (DivS i d)                      = Div (desugar i) (desugar d)
desugar (IncS i)                        = Add (desugar i) (Num 1)
desugar (DecS i)                        = Sub (desugar i) (Num 1)
desugar (SqrtS i)                       = Sqrt (desugar i)
desugar (ExptS i d)                     = Expt (desugar i) (desugar d)
desugar (NotS b)                        = Not (desugar b)
desugar (AndS i d)                      = And (desugar i) (desugar d)
desugar (EqualS i d)                    = Equal (desugar i) (desugar d)
desugar (LessS i d)                     = Less (desugar i) (desugar d)
desugar (GreaterS i d)                  = Greater (desugar i) (desugar d) 
desugar (LessEqS i d)                   = Not (Greater (desugar i) (desugar d)) -- LessEq: a <= b ≡ (a < b) || (a == b) ≡ NOT((a > b))
desugar (GreaterEqS i d)                = Not (Less (desugar i) (desugar d)) -- GreaterEq: a >= b ≡ (a > b) || (a == b) ≡ NOT(a < b)
desugar (PairS i d)                     = Pair (desugar i) (desugar d)
desugar (FstS p)                        = Fst (desugar p)
desugar (SndS p)                        = Snd (desugar p)
desugar (NotEqualS i d)                 = Not (Equal (desugar i) (desugar d)) -- NotEqual: a != b ≡ NOT(a == b)
desugar (IdS x)                         = Id x
desugar (LetS [] b)                     = desugar b
desugar (LetS bindings body) =
  let (vars, exprs) = unzip bindings            -- separar nombres y expresiones
      fun = foldr Fun (desugar body) vars       -- Fun x1 (Fun x2 ... body)
  in foldl App fun (map desugar exprs)          -- aplicar todas las expresiones de golpe
desugar (LetRecS [] b)                  = desugar b
desugar (LetRecS bindings body) =
  let (vars, exprs) = unzip bindings           -- separar nombres y expresiones
      fun = foldr Fun (desugar body) vars      -- Fun x1 (Fun x2 ... body)
  in foldl App fun (map expandZ bindings)      -- Expandir Z en cada binding
desugar (LetAstS [] b)                  = desugar b
desugar (LetAstS ((v,e):xs) b)          = App (Fun v (desugar (LetAstS xs b))) (desugar e)
desugar (FunS [] c)                     = desugar c
desugar (FunS (x:xs) c)                 = Fun x (desugar (FunS xs c))
desugar (AppS f a)                      = App (desugar f) (desugar a)
desugar NilS                            = Nil
desugar (ConsS a d)                     = Cons (desugar a) (desugar d)
desugar (ListS [])                      = Nil
desugar (ListS (x:xs))                  = Cons (desugar x) (desugar (ListS xs))
desugar (HeadS l)                       = Head (desugar l)
desugar (TailS l)                       = Tail (desugar l)
desugar (IfS c t e)                     = If (desugar c) (desugar t) (desugar e)
desugar (If0S c t e)                    = If (Equal (desugar c) (Num 0)) (desugar t) (desugar e)
desugar (CondS [] e)                    = desugar e
desugar (CondS ((c,t):xs) e)            =  If (desugar c) (desugar t) (desugar (CondS xs e))

desugarV :: ASA -> ASAValue
desugarV (Num n)                        = NumV n
desugarV (Bool b)                       = BoolV b
desugarV (Add i d)                      = AddV (desugarV i) (desugarV d)
desugarV (Sub i d)                      = SubV (desugarV i) (desugarV d)
desugarV (Mul i d)                      = MulV (desugarV i) (desugarV d)
desugarV (Div i d)                      = DivV (desugarV i) (desugarV d)
desugarV (Sqrt i)                       = SqrtV (desugarV i)
desugarV (Expt i d)                     = ExptV (desugarV i) (desugarV d)
desugarV (Not b)                        = NotV (desugarV b)
desugarV (And i d)                      = AndV (desugarV i) (desugarV d)
desugarV (Equal i d)                    = EqualV (desugarV i) (desugarV d)
desugarV (Less i d)                     = LessV (desugarV i) (desugarV d)
desugarV (Greater i d)                  = GreaterV (desugarV i) (desugarV d)
desugarV (Pair i d)                     = PairV (desugarV i) (desugarV d)
desugarV (Fst p)                        = FstV (desugarV p)
desugarV (Snd p)                        = SndV (desugarV p)
desugarV (Id x)                         = IdV x
desugarV (Fun p b)                      = FunV p (desugarV b)
desugarV (App f a)                      = AppV (desugarV f) (desugarV a)
desugarV Nil                            = NilV
desugarV (Cons a d)                     = ConsV (desugarV a) (desugarV d)
desugarV (Head l)                       = HeadV (desugarV l)
desugarV (Tail l)                       = TailV (desugarV l)
desugarV (If c t e)                     = IfV (desugarV c) (desugarV t) (desugarV e)
desugarV (Error msg)                    = ErrorV msg