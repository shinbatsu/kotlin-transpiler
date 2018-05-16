{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ViewPatterns #-}

module Parsers where

import Data.Char
import Data.List
import Control.Monad
import Control.Applicative

newtype Parser a = Parser { parse :: String -> [(a, String)]  }

parseCode :: Parser a -> String -> Either String a
parseCode m (parse m -> [(res, [])]) = Right res
parseCode _ _                        = Left "Something went wrong?"
