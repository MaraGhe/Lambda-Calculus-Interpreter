module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative

import Lambda
import Binding

import Data.Char (isAlpha)

newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

item :: Parser Char
item = Parser (\s -> case s of
                       (x:xs) -> Just (x, xs)
                       [] -> Nothing)

satisfy :: (Char -> Bool) -> Parser Char
satisfy predicate = Parser (\s -> case s of
                               (x:xs) | predicate x -> Just (x, xs)
                               _ -> Nothing)

parseVariable :: Parser Lambda
parseVariable = Parser (\s -> case span (`elem` ['a'..'z']) s of
      ("", _) -> Nothing
      (var, rest) -> Just (Var var, rest))


parseAbs :: Parser Lambda
parseAbs = Parser (\s -> case s of
    ('\\':xs) ->
        case parse parseVariable xs of
            Just (Var var, '.':rest) -> Just (Abs var (parseLambda rest), rest)
            _ -> Nothing
    _ -> Nothing)

parseApp :: Parser Lambda
parseApp = Parser (\s -> case s of
    ('(':xs) ->
        let body = init xs
            (left, right) = splitApp body 0
        in if null left || null right
           then Nothing
           else Just (App (parseLambda left) (parseLambda right), "")
    _ -> Nothing)
  where
    splitApp :: String -> Int -> (String, String)
    splitApp [] _ = ("", "")
    splitApp ('(':cs) n = let (l, r) = splitApp cs (n + 1) in ('(' : l, r)
    splitApp (')':cs) n = let (l, r) = splitApp cs (n - 1) in (')' : l, r)
    splitApp (' ':cs) 0 = ("", cs)
    splitApp (c:cs) n = let (l, r) = splitApp cs n in (c : l, r)

parseMacro :: Parser Lambda
parseMacro = Parser (\s -> case span (`elem` (['A'..'Z'] ++ ['0'..'9'])) s of
    ("", _) -> Nothing
    (macro, rest) -> Just (Macro macro, rest))

-- 2.1. / 3.2.
parseLambda :: String -> Lambda
parseLambda s =
    case parse parseAbs s of
        Just (result, rest) -> result
        Nothing ->
            case parse parseApp s of
                Just (result, rest) -> result
                Nothing ->
                    case parse parseMacro s of
                        Just (result, rest) -> result
                        Nothing -> case parse parseVariable s of
                            Just (result, "") -> result
                            _ -> Var ""


-- 3.3.
parseLine :: String -> Either String Line
parseLine str =
  case break (== '=') str of
    (name, '=':expr) ->
      if null expr then Left "Invalid macro expression"
      else if all (`elem` ['A'..'Z'] ++ ['0'..'9']) name && not (null name)
        then case parseLambda expr of
               Var "" -> Left "Invalid macro expression"
               result -> Right (Binding name result)
        else Left "Invalid macro name"
    (_, "") ->
      case parseLambda str of
        Var "" -> Left "Parse error in expression"
        result -> Right (Eval result)
