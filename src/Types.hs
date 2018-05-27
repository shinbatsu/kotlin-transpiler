{-# LANGUAGE ApplicativeDo #-}

module Types where

import Control.Applicative
import Control.Monad

import Parsers
import Annotations
import LexicalStructure
import {-# SOURCE #-} Modifiers
import {-# SOURCE #-} Rules

typeP :: Parser String
typeP = do
  newLines0P
  m <- typeModifiersP
  r <- typeReferenceP
  return $ m ++ r
--

typeReferenceP :: Parser String
typeReferenceP = tokenLP $ do
  a <- o
  r <- option0 [] $ reservedLP "?"
  return a
  where o = reservedLP "dynamic"
          <|> functionTypeP
          <|> userTypeP
          -- <|> nullableTypeP
          <|> bracketsP typeReferenceP
--  

typeArgumentsP :: Parser String
typeArgumentsP = do
  reservedLP "<"
  ts <- reservedLP "," \|/ typeP
  reservedLP ">"
  return $ '<' : join ts ++ ">"
--

typeParametersP :: Parser String
typeParametersP = do
  reservedLP "<"
  tps <- reservedLP "," \|/ typeParameterP
  reservedLP ">"
  return $ '<' : join tps ++ ">"
--

typeParameterP :: Parser String
typeParameterP = do
  newLines0P
  m <- modifiersP
  newLines0P
  n <- simpleNameP
  e <- option0 [] $ do
    reservedLP ":"
    t <- userTypeP
    return $ "extends " ++ t
  return $ m ++ n ++ e
--
