module Lambda where

import Data.List (nub, (\\))
import Data.List (find)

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
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env,x:xb,y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
vars :: Lambda -> [String]
vars (Var x) = [x]
vars (App l1 l2) = nub (vars l1 ++ vars l2)
vars (Abs x l) = nub (x : vars l)

-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (App l1 l2) = nub (freeVars l1 ++ freeVars l2)
freeVars (Abs x l) = filter (/=x) (freeVars l)

-- 1.3.
alphabet :: [String]
alphabet = concatMap (\n -> sequence (replicate n ['a'..'z'])) [1..]
newVar :: [String] -> String
newVar str = head (filter (`notElem` str) alphabet)

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var x) = True
isNormalForm (App (Abs x e) l) = False
isNormalForm (App l1 l2) = isNormalForm l1 && isNormalForm l2
isNormalForm (Abs x l) = isNormalForm l

-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x (Var y) e
    | x == y = e
    | otherwise = (Var y)
reduce x (App l1 l2) e = App (reduce x l1 e) (reduce x l2 e)
reduce x (Abs y l) e
    | x == y = Abs y l
    | y `elem` freeVars e =
        let y2 = newVar (freeVars l ++ freeVars e ++ [x])
            l2 = reduce y l (Var y2)
        in Abs y2 (reduce x l2 e)
    | otherwise = Abs y (reduce x l e)

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (App (Abs x l1) l2) = reduce x l1 l2
normalStep (App l1 l2) =
    if isNormalForm l1 then App l1 (normalStep l2)
    else App (normalStep l1) l2
normalStep (Abs x l) = Abs x (normalStep l)
normalStep other = other

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (App (Abs x l1) l2) =
    if isNormalForm l2 then reduce x l1 l2
    else App (Abs x l1) (applicativeStep l2)
applicativeStep (App l1 l2) =
    if isNormalForm l1 then App l1 (applicativeStep l2)
    else App (applicativeStep l1) l2
applicativeStep (Abs x l) = Abs x (applicativeStep l)
applicativeStep other = other

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify f l =
    let l2 = f l in
        if (l2 == l) then [l]
        else l : simplify f l2


normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep
