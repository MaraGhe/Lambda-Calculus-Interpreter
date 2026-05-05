module Binding where

import Lambda

type Context = [(String, Lambda)]

data Line = Eval Lambda 
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

-- 3.1.
simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx step expr =
  case replaceMacros ctx expr of
    Right l -> Right (simplify step l)
    Left err -> Left err
  where
    replaceMacros :: Context -> Lambda -> Either String Lambda
    replaceMacros ctx (Var x) = Right (Var x)
    replaceMacros ctx (Abs x l) = do
      l' <- replaceMacros ctx l
      Right (Abs x l')
    replaceMacros ctx (App l1 l2) = do
      l1' <- replaceMacros ctx l1
      l2' <- replaceMacros ctx l2
      Right (App l1' l2')
    replaceMacros ctx (Macro macro) =
      case lookup macro ctx of
        Just l -> Right l
        Nothing -> Left "err"

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
