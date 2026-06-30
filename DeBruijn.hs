module DeBruijn where

import Lambda (Lambda(..))
import Data.List (elemIndex)

type Context = [String]

data DeBruijn = DBVar Int
              | DBFree String
              | DBApp DeBruijn DeBruijn
              | DBAbs String DeBruijn

instance Show DeBruijn where
    show (DBVar n) = show n
    show (DBFree x) = x
    show (DBApp e1 e2) = "(" ++ show e1 ++ " " ++ show e2 ++ ")"
    show (DBAbs _ e) = "λ " ++ show e

instance Eq DeBruijn where
    (DBVar n) == (DBVar m) = n == m
    (DBFree _) == (DBFree _) = True
    (DBApp e1 e2) == (DBApp f1 f2) = e1 == f1 && e2 == f2
    (DBAbs _ e) == (DBAbs _ f) = e == f
    _ == _ = False

-- 4.1.
toDB :: Context -> Lambda -> DeBruijn
toDB context (Var var) = case elemIndex var context of
                        Just idx -> DBVar idx
                        Nothing -> DBFree var
toDB context (App l1 l2) = DBApp (toDB context l1) (toDB context l2)
toDB context (Abs arg lambda) = DBAbs arg (toDB (arg : context) lambda) 
toDB context (Macro macro) = DBFree macro

-- 4.2.
fromDB :: Context -> DeBruijn -> Lambda
fromDB context (DBVar idx) = Var (context !! idx)
fromDB context (DBApp l1 l2) = App (fromDB context l1) (fromDB context l2)
fromDB context (DBAbs arg lambda) = Abs arg (fromDB (arg : context) lambda)  
fromDB context (DBFree var) = Var var 


-- 4.3.
isNormalForm :: DeBruijn -> Bool
isNormalForm (DBFree var) = True
isNormalForm (DBVar var) = True
isNormalForm (DBApp (DBAbs _ _ ) _) = False 
isNormalForm (DBApp e1 e2) = isNormalForm e1  && isNormalForm e2
isNormalForm (DBAbs arg lambda) = isNormalForm lambda


shift :: Int -> Int -> DeBruijn -> DeBruijn
shift d k (DBVar n)   = if n >= k 
    then DBVar (n + d) else DBVar n
shift _ _ (DBFree x)  = DBFree x
shift d k (DBAbs h e) = DBAbs h (shift d (k + 1) e)
shift d k (DBApp e1 e2) = DBApp (shift d k e1) (shift d k e2)

-- 4.4.
reduce :: DeBruijn -> DeBruijn -> DeBruijn
reduce val e = subst 0 e
  where
    subst :: Int -> DeBruijn -> DeBruijn
    subst k (DBVar n)
        | n == k    = shift k 0 val
        | n > k     = DBVar (n - 1)
        | otherwise = DBVar n
    
    subst _ (DBFree x) = DBFree x
    subst k (DBAbs h body) = DBAbs h (subst (k + 1) body)
    subst k (DBApp e1 e2)  = DBApp (subst k e1) (subst k e2)
-- 4.5.
normalStep :: DeBruijn -> DeBruijn
normalStep (DBVar var) = DBVar var
normalStep (DBFree var) = DBFree var
normalStep (DBApp (DBAbs arg lambda) e) = reduce e lambda
normalStep (DBApp e1 e2)
    | e1' == e1 = DBApp e1 (normalStep e2)
    | otherwise = DBApp e1' e2
    where 
        e1' = normalStep e1
normalStep (DBAbs arg lambda) = DBAbs arg (normalStep lambda)

-- 4.6.
applicativeStep :: DeBruijn -> DeBruijn
applicativeStep (DBVar var) = DBVar var
applicativeStep (DBFree var) = DBFree var
applicativeStep (DBAbs arg lambda) = DBAbs arg (applicativeStep lambda)
applicativeStep (DBApp e1 e2)
  | not (isNormalForm e1) = DBApp (applicativeStep e1) e2
  | not (isNormalForm e2) = DBApp e1 (applicativeStep e2)
  | DBAbs _ lambda <- e1   = reduce e2 lambda
  | otherwise             = DBApp e1 e2
-- 4.7.
simplify :: (DeBruijn -> DeBruijn) -> DeBruijn -> [DeBruijn]
simplify step dblambda
    | isNormalForm dblambda = [dblambda]
    | otherwise = dblambda : simplify step (step dblambda)

normal :: DeBruijn -> [DeBruijn]
normal = simplify normalStep

applicative :: DeBruijn -> [DeBruijn]
applicative = simplify applicativeStep
