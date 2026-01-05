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
        eq (Abs x e) (Abs y f) (env,xb,yb) = eq e f ((x,y):env,x:xb,y:yb)
        eq (Macro x) (Macro y) _ = x == y
        eq _ _ _ = False

-- 1.1.
vars :: Lambda -> [String]
vars (Var x) = [x]
vars (Macro x) = [x]
vars (App e1 e2) = nub (vars e1 ++ vars e2)
vars (Abs x e) = nub (x : vars e)

-- 1.2.
freeVars :: Lambda -> [String]
freeVars (Var x) = [x]
freeVars (Macro x) = [] -- macro nu e o variabila libera
freeVars (App e1 e2) = nub (freeVars e1 ++ freeVars e2)
freeVars (Abs x e) = freeVars e \\ [x]

-- 1.3.
newVar :: [String] -> String
newVar used = findVar 1
  where
    alphabet = ['a'..'z']

    -- generează toate variabilele de lungime n, în ordine lex
    varsOfLength :: Int -> [String]
    varsOfLength 0 = [""]
    varsOfLength n = [ c : v | c <- alphabet, v <- varsOfLength (n-1) ]

    findVar :: Int -> String
    findVar n =
      case filter (`notElem` used) (varsOfLength n) of
        (x:_) -> x
        []    -> findVar (n+1)

-- 1.4.
isNormalForm :: Lambda -> Bool
isNormalForm (Var _) = True
isNormalForm (Macro _) = True
isNormalForm (Abs _ e) = isNormalForm e
isNormalForm (App (Abs _ _) _) = False
isNormalForm (App e1 e2) = isNormalForm e1 && isNormalForm e2

-- 1.5.
reduce :: String -> Lambda -> Lambda -> Lambda
reduce x (Var y) e2
  | x == y = e2
  | otherwise = Var y
reduce x (Macro y) _ = Macro y
reduce x (App e1 e2) e = App (reduce x e1 e) (reduce x e2 e)
reduce x (Abs y e1) e
  | x == y = Abs y e1  -- variabila este legata, deci substituim nimic in interior
  | y `elem` freeVars e =  -- variabila legata y este in e (e2), deci trebuie rename
      let used = nub (vars e ++ vars e1 ++ [x])  -- variabile deja folosite
          y' = newVar used
          e1' = reduce y e1 (Var y')  -- renaming: [y := y'] în e1
      in Abs y' (reduce x e1' e)
  | otherwise = Abs y (reduce x e1 e)

-- 1.6.
normalStep :: Lambda -> Lambda
normalStep (App (Abs x e1) e2) = reduce x e1 e2
normalStep (App e1 e2)
  | not (isNormalForm e1) = App (normalStep e1) e2
  | otherwise = App e1 (normalStep e2)
normalStep (Abs x e) = Abs x (normalStep e)
normalStep e = e

-- 1.7.
applicativeStep :: Lambda -> Lambda
applicativeStep (App (Abs x e1) e2)
  | not (isNormalForm e2) = App (Abs x e1) (applicativeStep e2)
  | otherwise = reduce x e1 e2
applicativeStep (App e1 e2)
  | not (isNormalForm e1) = App (applicativeStep e1) e2
  | otherwise = App e1 (applicativeStep e2)
applicativeStep (Abs x e) = Abs x (applicativeStep e)
applicativeStep e = e

-- 1.8.
simplify :: (Lambda -> Lambda) -> Lambda -> [Lambda]
simplify step e
  | isNormalForm e = [e]
  | otherwise = e : simplify step (step e)

normal :: Lambda -> [Lambda]
normal = simplify normalStep

applicative :: Lambda -> [Lambda]
applicative = simplify applicativeStep


