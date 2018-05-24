{-# LANGUAGE ApplicativeDo #-}

module LexicalStructure where

import Control.Applicative
import Control.Monad

import Parsers

alpha :: String
alpha = ['a' .. 'z'] ++ ['A' .. 'Z']

digit :: String
digit = ['0' .. '9']

hexDigitP :: Parser Char
hexDigitP = oneOf $ digit ++ ['a' .. 'f'] ++ ['A' .. 'F']

integerLiteralP :: Parser String
integerLiteralP = do
  t <- some $ digitP <|> charP '_'
  return [ c | c <- t, c /= '_' ]
--

floatLiteralP :: Parser String
floatLiteralP = do
  i <- integerLiteralP
  charP '.'
  r <- integerLiteralP
  -- charP 'F' <|> charP 'f'
  return $ i ++ "." ++ r
--

hexadecimalLiteralP :: Parser String
hexadecimalLiteralP = do
  stringP "0x"
  t <- some $ hexDigitP <|> charP '_'
  return $ "0x" ++ [ c | c <- t, c /= '_' ]
--

characterLiteralP :: Parser String
characterLiteralP = do
  charP '\''
  c <- oneCharP
  charP '\''
  return ['\'', c, '\'']
--