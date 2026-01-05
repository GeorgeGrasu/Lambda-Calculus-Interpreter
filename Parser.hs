module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative
import Data.Char (isUpper, isDigit, isSpace, isLower)
import Lambda
import Binding

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

-- Instante necesare
instance Functor Parser where
  fmap f (Parser p) = Parser $ \input ->
    case p input of
      Nothing       -> Nothing
      Just (a, cs)  -> Just (f a, cs)

instance Applicative Parser where
  pure a = Parser $ \input -> Just (a, input)
  (Parser pf) <*> (Parser pa) = Parser $ \input ->
    case pf input of
      Nothing       -> Nothing
      Just (f, cs1) -> case pa cs1 of
                         Nothing       -> Nothing
                         Just (a, cs2) -> Just (f a, cs2)

instance Monad Parser where
  return = pure
  (Parser pa) >>= f = Parser $ \input ->
    case pa input of
      Nothing      -> Nothing
      Just (a, cs) -> parse (f a) cs

instance Alternative Parser where
  empty = Parser $ const Nothing
  (Parser p1) <|> (Parser p2) = Parser $ \input ->
    p1 input <|> p2 input

-- Parsere de caractere
satisfy :: (Char -> Bool) -> Parser Char
satisfy f = Parser $ \input -> case input of
  (c:cs) | f c -> Just (c, cs)
  _            -> Nothing

char :: Char -> Parser Char
char c = satisfy (== c)

spaces :: Parser ()
spaces = many (char ' ') >> return ()

-- Identificatori
ident :: Parser String
ident = some (satisfy isLower)

macroIdent :: Parser String
macroIdent = some (satisfy (\c -> isUpper c || isDigit c))

-- Parsare expresii Lambda
parseVar :: Parser Lambda
parseVar = Var <$> ident

parseMacro :: Parser Lambda
parseMacro = Macro <$> macroIdent

parseAbs :: Parser Lambda
parseAbs = do
  char '\\' <|> char 'λ'
  spaces
  v <- ident
  spaces
  char '.'
  spaces
  body <- parseLambdaP
  return $ Abs v body

parseApp :: Parser Lambda
parseApp = do
  char '('
  spaces
  e1 <- parseLambdaP
  spaces
  e2 <- parseLambdaP
  spaces
  char ')'
  return $ App e1 e2

parseLambdaP :: Parser Lambda
parseLambdaP = parseAbs <|> parseApp <|> parseMacro <|> parseVar

-- Interfața externă
parseLambda :: String -> Lambda
parseLambda input =
  case parse parseLambdaP input of
    Just (e, "")  -> e
    Just (_, rest) -> error $ "Input not fully consumed: " ++ rest
    Nothing        -> error "Failed to parse lambda expression"

trim :: String -> String
trim = f . f where f = reverse . dropWhile isSpace

parseLine :: String -> Either String Line
parseLine str =
  case break (== '=') str of
    (lhs, '=':rhs) ->
      let name = trim lhs
          body = trim rhs
      in case parse parseLambdaP body of
           Just (e, "") -> Right $ Binding name e
           _            -> Left "Invalid lambda expression in let-binding"
    _ ->
      case parse parseLambdaP str of
        Just (e, "") -> Right $ Eval e
        _            -> Left "Invalid lambda expression"
