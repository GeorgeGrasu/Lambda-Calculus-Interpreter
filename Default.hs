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

-- 4.1. Boolean encodings (Church booleans)
-- TRUE  = λx.λy.x
-- FALSE = λx.λy.y
bTrue  = Abs "x" $ Abs "y" $ vx
bFalse = Abs "x" $ Abs "y" $ vy

-- AND = λp.λq. p q p
bAnd =
  Abs "p" $ Abs "q" $
    App (App (Var "p") (Var "q")) (Var "p")

-- OR = λp.λq. p p q
bOr =
  Abs "p" $ Abs "q" $
    App (App (Var "p") (Var "p")) (Var "q")

-- NOT = λp. p FALSE TRUE
bNot =
  Abs "p" $
    App (App (Var "p") bFalse) bTrue

-- XOR = λp.λq. p (NOT q) q
bXor =
  Abs "p" $ Abs "q" $
    App (App (Var "p")
             (App (App (Var "q") bFalse) bTrue))
        (Var "q")

-- 4.2. Pair encodings (Church pairs)
-- PAIR   = λx.λy.λf. f x y
-- FIRST  = λp. p (λx.λy. x)
-- SECOND = λp. p (λx.λy. y)
pair =
  Abs "x" $ Abs "y" $
    Abs "f" $ App (App (Var "f") (Var "x")) (Var "y")

first =
  Abs "p" $ App (Var "p") (Abs "x" $ Abs "y" $ vx)

second =
  Abs "p" $ App (Var "p") (Abs "x" $ Abs "y" $ vy)

-- 4.3. Natural number encodings (Church numerals)
-- N0 = λf.λx. x
-- N1 = λf.λx. f x
-- N2 = λf.λx. f (f x)
n0 =
  Abs "f" $ Abs "x" $ vx

n1 =
  Abs "f" $ Abs "x" $ App (Var "f") (Var "x")

n2 =
  Abs "f" $ Abs "x" $ App (Var "f") (App (Var "f") (Var "x"))

-- SUCC = λn.λf.λx. f (n f x)
nSucc =
  Abs "n" $
    Abs "f" $
      Abs "x" $
        App (Var "f") (App (App (Var "n") (Var "f")) (Var "x"))

-- PRED = λn.λf.λx. n (λg.λh. h (g f)) (λu. x) (λu. u)
nPred =
  Abs "n" $
    Abs "f" $
      Abs "x" $
        App
          (App
            (App (Var "n")
                 (Abs "g" $ Abs "h" $ App (Var "h") (App (Var "g") (Var "f"))))
            (Abs "u" $ Var "x"))
          (Abs "u" $ Var "u")

-- ADD = λm.λn.λf.λx. m f (n f x)
nAdd =
  Abs "m" $
    Abs "n" $
      Abs "f" $
        Abs "x" $
          App
            (App (Var "m") (Var "f"))
            (App (App (Var "n") (Var "f")) (Var "x"))

-- SUB = λm.λn. n PRED m
nSub =
  Abs "m" $
    Abs "n" $
      App (App (Var "n") nPred) (Var "m")

-- MULT = λm.λn.λf.λx. m (n f) x
nMult =
  Abs "m" $
    Abs "n" $
      Abs "f" $
        Abs "x" $
          App (App (Var "m") (App (Var "n") (Var "f"))) (Var "x")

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
    , ("ADD", nAdd)
    , ("SUB", nSub)
    , ("MULT", nMult)
    ]
