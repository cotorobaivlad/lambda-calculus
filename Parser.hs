module Parser (parseLambda, parseLine) where

import Control.Monad
import Control.Applicative

import Lambda
import Code
import Data.Maybe (Maybe(Nothing))
import Data.Char (isAlpha, isAlphaNum, isAsciiUpper, isDigit, isLower)


newtype Parser a = Parser { parse :: String -> Maybe (a, String) }

instance Monad Parser where
    mp >>= f = Parser $ \s ->
                case parse mp s of
                     Nothing -> Nothing
                     Just (v, r) -> parse (f v) r
    return = pure

instance Applicative Parser where
    af <*> mp = do 
        f <- af
        v <- mp
        return (f v)
    pure x = Parser $ \s -> Just (x, s)

instance Functor Parser where 
    fmap f mp = do 
        x <- mp
        return (f x)

instance Alternative Parser where
    empty = failParser
    p1 <|> p2 = Parser $ \s -> 
                        case parse p1 s of 
                            Nothing -> parse p2 s
                            Just pair -> Just pair
                        
failParser :: Parser a 
failParser = Parser $ \s -> Nothing

predicateParser :: (Char -> Bool) -> Parser Char
predicateParser p = Parser $ \s ->
                        case s of
                            [] -> Nothing
                            (x:xs) -> if p x then 
                                Just (x,xs) else Nothing

charParser :: Char -> Parser Char
charParser c = predicateParser (== c)

plusParser :: Parser a -> Parser [a]
plusParser p =
    do 
        x <- p
        xs <- starParser p
        return (x:xs)

starParser :: Parser a -> Parser [a]
starParser p = plusParser p <|> return []

whitespaceParser :: Parser String
whitespaceParser = starParser (charParser ' ')

varParser :: Parser String 
varParser = 
    do x <- predicateParser isLower
       xs <- starParser (predicateParser isLower)
       return (x:xs)

macroParser :: Parser String
macroParser =
    do x <- predicateParser (\c -> isAsciiUpper c || isDigit c)
       xs <- starParser (predicateParser (\c -> isAsciiUpper c || isDigit c))
       return (x:xs)

lambdaParser :: Parser Lambda
lambdaParser = absParser <|> appParser

absParser :: Parser Lambda
absParser = do
    whitespaceParser
    charParser '\\'
    v <- varParser
    whitespaceParser
    charParser '.'
    body <- lambdaParser
    return (Abs v body)


appParser :: Parser Lambda
appParser = do
    whitespaceParser
    first <- atomParser
    rest <- starParser (do
        whitespaceParser
        atomParser)
    return (foldl App first rest)

atomParser :: Parser Lambda
atomParser = parLambdaParser <|> (Macro <$> macroParser) <|> (Var <$> varParser)

parLambdaParser :: Parser Lambda
parLambdaParser = do
    whitespaceParser
    charParser '('
    whitespaceParser
    lambda <- lambdaParser
    whitespaceParser
    charParser ')'
    return lambda

lineParser :: Parser Line
lineParser = macroBindingParser <|> evaluationParser

macroBindingParser :: Parser Line
macroBindingParser = do
    whitespaceParser
    macroName <- macroParser
    whitespaceParser
    charParser '='
    body <- lambdaParser
    return (Binding macroName body)

evaluationParser :: Parser Line
evaluationParser = do
    whitespaceParser
    lambda <- lambdaParser
    return (Eval lambda)

-- 2.1. / 3.2.
parseLambda :: String -> Lambda
parseLambda s = 
    case parse lambdaParser s of 
        Just (e, "") -> e
        Just (_, r) -> error ("Parsing stopped early. Leftover: " ++ show r)
        Nothing -> error "Invalid Lambda syntax."
--3.3
parseLine :: String -> Either String Line
parseLine s = 
    case parse lineParser s of
        Just (line, "") -> Right line
        Just (_, extra) -> Left ("Syntax error, unexpected trailing characters: " ++ extra)
        Nothing -> Left "Failed to parse command line instruction."