module Lambda where

import Data.List (nub, (\\))

data Lambda = Var String
            | App Lambda Lambda
            | Abs String Lambda
            | Macro String

instance Show Lambda where
    show (Var x) = x
    show (App e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    
    show (Abs x e) = "λ" ++ x ++ "." ++ show e
    show (Macro x) = x

instance Eq Lambda where
    e1 == e2 = eq e1 e2 ([],[],[])
      where
        eq (Var x) (Var y) (env,xb,yb) = elem (x,y) env || (not $ elem x xb || elem y yb)
        eq (App e1 e2) (App f1 f2) env = eq e1 f1 env && eq e2 f2 env
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env, x:xb, y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
vars :: Lambda -> [String]
vars (Var x) = [x]
vars (App e1 e2) = nub (vars e1 ++ vars e2)
vars (Abs x e) = nub (x : vars e)
vars (Macro _) = []
-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (App e1 e2) = nub (freeVars e1 ++ freeVars e2)
freeVars (Abs x e) = freeVars e \\ [x]
freeVars (Macro _) = []

-- 1.3.
newVar :: [String] -> String
newVar strings = head [v | v <- allVars, v `notElem` strings]
  where
    allVars :: [String]
    allVars = map (\c -> [c]) ['a'..'z'] ++ [w ++ [c] | w <- allVars, c <- ['a'..'z']]

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var _) = True
isNormalForm (App (Abs _ _) _) = False
isNormalForm (App e1 e2) = isNormalForm e1 && isNormalForm e2
isNormalForm (Abs _ e) = isNormalForm e
isNormalForm (Macro _) = True

-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x (Var y) e_2
    | x == y    = e_2
    | otherwise = Var y

reduce x (App e1 e2) e_2 = App (reduce x e1 e_2) (reduce x e2 e_2)

reduce x (Abs y e) e_2
    | x == y    = Abs y e
    | y `elem` freeVars e_2 = 
        let z = newVar (vars e ++ freeVars e_2 ++ [x])
            e' = reduce y e (Var z)
        in Abs z (reduce x e' e_2)
    | otherwise = Abs y (reduce x e e_2)

reduce _ (Macro m) _ = Macro m

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (Var x) = Var x
normalStep (App (Abs x e1) e2) = reduce x e1 e2
normalStep (App e1 e2)
    | not (isNormalForm e1) = App (normalStep e1) e2
    | otherwise = App e1 (normalStep e2)
normalStep (Abs x e) = Abs x (normalStep e)

normalStep (Macro m) = Macro m

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (Var x) = Var x
applicativeStep (App e1 e2)
    | not (isNormalForm e1) = App (applicativeStep e1) e2
    | not (isNormalForm e2) = App e1 (applicativeStep e2)
    | Abs x e1' <- e1 = reduce x e1' e2
    | otherwise = App e1 e2
applicativeStep (Abs x e) = Abs x (applicativeStep e)
applicativeStep (Macro m) = Macro m

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify step expr
    | isNormalForm expr = [expr]
    | otherwise = expr : simplify step (step expr)

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
