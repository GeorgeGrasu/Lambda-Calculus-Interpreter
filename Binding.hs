module Binding where

import Lambda
import Data.Maybe (fromMaybe)
import Control.Monad (foldM)

type Context = [(String, Lambda)]

data Line = Eval Lambda
          | Binding String Lambda deriving (Eq)

instance Show Line where
    show (Eval l) = show l
    show (Binding s l) = s ++ " = " ++ show l

-- 3.1.
expandMacros :: Context -> Lambda -> Either String Lambda
expandMacros ctx = go
  where
    go (Var x) = Right $ Var x
    go (App e1 e2) = App <$> go e1 <*> go e2
    go (Abs x e) = Abs x <$> go e
    go (Macro name) = case lookup name ctx of
        Just e  -> go e
        Nothing -> Left $ "Unknown macro: " ++ name

simplifyCtx :: Context -> (Lambda -> Lambda) -> Lambda -> Either String [Lambda]
simplifyCtx ctx step expr = do
    expanded <- expandMacros ctx expr
    Right $ simplify step expanded

normalCtx :: Context -> Lambda -> Either String [Lambda]
normalCtx ctx = simplifyCtx ctx normalStep

applicativeCtx :: Context -> Lambda -> Either String [Lambda]
applicativeCtx ctx = simplifyCtx ctx applicativeStep
