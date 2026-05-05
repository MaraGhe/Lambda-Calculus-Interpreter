module Default where

import Lambda
import Binding

-- Variables (for convenience)
vx = Var "x"
vy = Var "y"
vz = Var "z"
vf = Var "f"
vg = Var "g"
vh = Var "h"
vm = Var "m"
vn = Var "n"

-- Basic combinators
m = Abs "x" $ App vx vx
i = Abs "x" $ vx
k = Abs "x" $ Abs "y" $ vx
ki = Abs "x" $ Abs "y" $ vy
c = Abs "x" $ Abs "y" $ Abs "z" $ App (App vx vz) vy
y = Abs "f" $ App fix fix
  where fix = Abs "x" $ App vf (App vx vx)

-- 4.1. Boolean encodings
bTrue = k
bFalse = ki
bAnd = Abs "x" $ Abs "y" $ App (App vx vy) vx
bOr = Abs "x" $ Abs "y" $ App (App vx vx) vy
bNot = Abs "x" $ App (App vx bFalse) bTrue
bXor = Abs "x" $ Abs "y" $ App (App vx (App bNot vy)) vy

-- 4.2. Pair encodings
pair = Abs "x" $ Abs "y" $ Abs "f" $ App (App vf vx) vy
first = Abs "p" $ App (Var "p") k
second = Abs "p" $ App (Var "p") ki

-- 4.3. Natural number encodings
n0 = Abs "f" $ Abs "x" $ vx
n1 = Abs "f" $ Abs "x" $ App vf vx
n2 = Abs "f" $ Abs "x" $ App vf (App vf vx)
nSucc = Abs "n" $ Abs "f" $ Abs "x" $
          App vf (App (App (Var "n") vf) vx)
nPred = Abs "n" $
          Abs "f" $
            Abs "x" $
              App (App (App (Var "n")
                (Abs "g" $ Abs "h" $ App (Var "h") (App (Var "g") (Var "f"))))
                (Abs "u" $ vx))
              (Abs "u" $ Var "u")
nAdd = Abs "m" $ Abs "n" $ Abs "f" $ Abs "x" $
         App (App (Var "m") vf) (App (App (Var "n") vf) vx)
nSub = Abs "m" $ Abs "n" $ App (App (Var "n") nPred) (Var "m")
nMult = Abs "m" $ Abs "n" $ Abs "f" $
           App (Var "m") (App (Var "n") vf)

-- Default Context
defaultContext :: Context
defaultContext = 
    [ ("M", m)
    , ("I", i)
    , ("K", k)
    , ("KI", ki)
    , ("C", c)
    , ("Y", y)
    , ("TRUE", bTrue)
    , ("FALSE", bFalse)
    , ("AND", bAnd)
    , ("OR", bOr)
    , ("NOT", bNot)
    , ("XOR", bXor)
    , ("PAIR", pair)
    , ("FST", first)
    , ("SND", second)
    , ("N0", n0)
    , ("N1", n1)
    , ("N2", n2)
    , ("SUCC", nSucc)
    , ("PRED", nPred)
    ,("ADD", nAdd)
    , ("SUB", nSub)
    , ("MULT", nMult)
    ]
