module Code where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

-- 3.1.
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx step expr = do
    lambda <- expandMacros ctx expr
    return (simplify step lambda)

expandMacros :: Context -> Lambda -> Either String Lambda
expandMacros ctx (Var x) = return (Var x)

expandMacros ctx (Abs x e) = do
    e' <- expandMacros ctx e
    return (Abs x e')

expandMacros ctx (App e1 e2) = do
    e1' <- expandMacros ctx e1
    e2' <- expandMacros ctx e2
    return (App e1' e2')

expandMacros ctx (Macro m) = 
    case lookup m ctx of
        Just l  -> expandMacros ctx l
        Nothing -> Left ("Macro " ++ m ++ " is undefined in the current context.")

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
