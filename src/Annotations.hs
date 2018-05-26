{-# LANGUAGE ApplicativeDo #-}

module Annotations where

import Control.Applicative
import Control.Monad

import Data.Char

import Parsers
import LexicalStructure

import {-# SOURCE #-} Types
import {-# SOURCE #-} Rules

annotationsP :: Parser String
annotationsP = do
  s <- some . tokenLP $ annotationP <|> annotationListP
  return $ join s
--
annotationP :: Parser String
annotationP = do
  reservedLP "@"
  s <- option0 [] $ do
    a <- annotationUseSiteTargetP
    reservedLP ":"
    return $ a ++ ":"
  u <- unescapedAnnotationP
  return $ '@' : s ++ mapped u
  where mapped [     ] = []
        mapped (h : t) = toLower h : t
--

annotationListP :: Parser String
annotationListP = do
  reservedP "@"
  s <- option0 [] $ do
    a <- annotationUseSiteTargetP
    reservedLP ":"
    return []
  reservedLP "["
  u <- some unescapedAnnotationP
  reservedLP "]"
  return $ '@' : s ++ join u
--
