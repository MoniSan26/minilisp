module SSInterp where
import Prelude hiding (lookup)
import Desugar

type Env = [(String,ASAValue)]

smallStep :: ASAValue -> Env -> (ASAValue, Env)
smallStep (IdV i) env                           = (lookup i env, env)
smallStep (NumV n) env                          = (NumV n, env)
smallStep (BoolV b) env                         = (BoolV b, env)
smallStep (AddV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (AddV (NumV n) (NumV m)) env          = (NumV (n + m), env)
smallStep (AddV (NumV n) d) env                 = (AddV (NumV n) (step d env), env)
smallStep (AddV i d) env                        = (AddV (step i env) d, env)
smallStep (SubV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (SubV (NumV n) (NumV m)) env          = (NumV (n - m), env)
smallStep (SubV (NumV n) d) env                 = (SubV (NumV n) (step d env), env)
smallStep (SubV i d) env                        = (SubV (step i env) d, env)
smallStep (MulV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (MulV (NumV n) (NumV m)) env          = (NumV (n * m), env)
smallStep (MulV (NumV n) d) env                 = (MulV (NumV n) (step d env), env)
smallStep (MulV i d) env                        = (MulV (step i env) d, env)
smallStep (DivV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (DivV (NumV n) (NumV 0)) env          = (ErrorV "Divisor invalido", env)
smallStep (DivV (NumV n) (NumV m)) env          = (NumV (div n m), env)
smallStep (DivV (NumV n) d) env                 = (DivV (NumV n) (step d env), env)
smallStep (DivV i d) env                        = (DivV (step i env) d, env)
smallStep (ExptV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (ExptV (NumV n) (NumV m)) env         = (NumV (n ^ m), env)
smallStep (ExptV (NumV n) d) env                = (ExptV (NumV n) (step d env), env)
smallStep (ExptV i d) env                       = (ExptV (step i env) d, env)
smallStep (SqrtV i) env
  | isError i                                   = (i, env)
smallStep (SqrtV (NumV n)) env                  = (NumV (round (sqrt (fromIntegral n))), env)
smallStep (SqrtV i) env                         = (SqrtV (step i env) , env)
smallStep (NotV i) env
  | isError i                                   = (i, env)
smallStep (NotV (BoolV b)) env                  = (BoolV (not b), env)
smallStep (NotV i) env                          = (NotV (step i env), env)
smallStep (AndV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (AndV (BoolV b) (BoolV c)) env        = (BoolV (b && c), env)
smallStep (AndV (BoolV b) d) env                = (AndV (BoolV b) (step d env), env)
smallStep (AndV i d) env                        = (AndV (step i env) d, env)
smallStep (EqualV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (EqualV NilV NilV) env                = (BoolV True, env)
smallStep (EqualV (NumV n) (NumV m)) env        = (BoolV (n == m), env)
smallStep (EqualV (ConsV _ _) NilV) env         = (BoolV False, env)  -- Lista no es NilV
smallStep (EqualV NilV (ConsV _ _)) env         = (BoolV False, env)  -- NilV no es lista
smallStep (EqualV (NumV n) d) env
  | isValue d                                   = (BoolV False, env)
  | otherwise                                   = (EqualV (NumV n) (step d env), env)
smallStep (EqualV (ConsV x xs) d) env           -- Nuevo caso para ConsV
  | isValue d                                   = (BoolV False, env)
  | otherwise                                   = (EqualV (ConsV x xs) (step d env), env)
smallStep (EqualV NilV d) env
  | isValue d                                   = (BoolV False, env)
  | otherwise                                   = (EqualV NilV (step d env), env)
smallStep (EqualV i d) env                      = (EqualV (step i env) d, env)
smallStep (LessV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (LessV (NumV n) (NumV m)) env         = (BoolV (n < m), env)
smallStep (LessV (NumV n) d) env                = (LessV (NumV n) (step d env), env)
smallStep (LessV i d) env                       = (LessV (step i env) d, env)
smallStep (GreaterV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (GreaterV (NumV n) (NumV m)) env      = (BoolV (n > m), env)
smallStep (GreaterV (NumV n) d) env             = (GreaterV (NumV n) (step d env), env)
smallStep (GreaterV i d) env                    = (GreaterV (step i env) d, env)
smallStep (PairV i d) env
  | isError i                                   = (i, env)
  | isError d                                   = (d, env)
smallStep (PairV i d) env    
  | isValue i && isValue d                      = (PairV i d, env)
  | isValue i                                   = (PairV i (step d env), env)
  | otherwise                                   = (PairV (step i env) d, env)
smallStep (FstV e) env
  | isError e                                   = (e, env)
smallStep (FstV(PairV i d)) env                 = (i, env)
smallStep (FstV e) env                          = (FstV (step e env), env)
smallStep (SndV e) env
  | isError e                                   = (e, env)
smallStep (SndV(PairV i d)) env                 = (d, env)
smallStep (SndV e) env                          = (SndV (step e env), env)
smallStep (IfV c t e) env
  | isError c                                   = (c, env)
smallStep (IfV (BoolV True) t e) env            = (t, env)
smallStep (IfV (BoolV False) t e) env           = (e, env)
smallStep (IfV c t e) env                       = (IfV (step c env) t e, env)
smallStep (ConsV x xs) env
  | isError x                                   = (x, env)
  | isError xs                                  = (xs, env)
smallStep (ConsV x xs) env
  | isValue x && isValue xs                     = (ConsV x xs, env)
  | isValue x                                   = (ConsV x (step xs env), env)
  | otherwise                                   = (ConsV (step x env) xs, env)
smallStep (HeadV e) env
  | isError e                                   = (e, env)
smallStep (HeadV NilV) env                      = (ErrorV "HeadV de lista vacia", env)
smallStep (HeadV (ConsV x xs)) env              = (x, env)
smallStep (HeadV e) env                         = (HeadV (step e env), env)
smallStep (TailV e) env
  | isError e                                   = (e, env)
smallStep (TailV NilV) env                      = (ErrorV "TailV de lista vacia", env)
smallStep (TailV (ConsV x xs)) env              = (xs,env)
smallStep (TailV e) env                         = (TailV (step e env), env)
smallStep (NilV) env                            = (NilV, env)
smallStep (FunV p b) env                        = (ClosureV p b env, env)
smallStep (AppV f a) env
  | isError f                                   = (f, env)
  | isError a                                   = (a, env)
smallStep (AppV f a) env
  | not (isValue f) =
      let (f', env') = smallStep f env
      in (AppV f' a, env')
smallStep (AppV (ClosureV p b env') a) env
  | not (isValue a) =
      let (a', env') = smallStep a env
      in (AppV (ClosureV p b env') a', env')
smallStep (AppV (ClosureV p b env') a) env
  | isValue a                                   = (ExprV b ((p, a) : env'), env)
smallStep (ExprV v env') env
  | isValue v                                   = (v, env)
  | otherwise                                   = (ExprV e1 env', env)
  where (e1, _)                                 = smallStep v env'
smallStep e env                                 = (ErrorV ("No se puede reducir mas: " ++ show e), env)

--Definimos la función lookup para las variables
lookup :: String -> Env -> ASAValue
lookup i [] = error ("Variable " ++ i ++ " not found")
lookup i ((j, v) : env)
    | i == j = v
    | otherwise = lookup i env

--Definimos una función auxiliar para hacer el step cuando los parámetros todavía no son values
step :: ASAValue -> Env -> ASAValue
step (ErrorV msg) _ = ErrorV msg                    -- Si es un error, lo devolvemos tal cual
step (ExprV e env) _                                 -- Evaluamos la expresión
  | isValue e = e
  | otherwise = ExprV (fst (smallStep e env)) env
step val _                                        -- Si ya es un valor, lo devolvemos tal cual
  | isValue val = val
step (IfV c t e) env = IfV (step c env) t e  -- <-- NO evaluar t ni e
step other env = fst (smallStep other env)        -- En cualquier otro caso (ConsV, PairV, AddV, etc.), aplicamos smallStep

--Definimos una función auxiliar para saber si el parámetro ya es un value
isValue :: ASAValue -> Bool
isValue (NumV _)           = True
isValue (BoolV _)          = True
isValue (ClosureV _ _ _)   = True
isValue (PairV a b)        = isValue a && isValue b
isValue (ConsV x xs)       = isValue x && isValue xs
isValue (NilV)             = True
isValue (ErrorV _)         = True
isValue _ = False

--Función auxiliar para ver si es error
isError :: ASAValue -> Bool
isError (ErrorV _) = True
isError _ = False

--Definimos la función del intérprete que se encarga de manejar la recursión para la correcta evaluación en smallStep
--Esto permite las funciones varíadicas
interp :: ASAValue -> Env -> ASAValue
interp e env
  | isValue e = e
  | otherwise =
    let (e', env') = smallStep e env
     in interp e' env'
