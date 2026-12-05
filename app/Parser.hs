{-# LANGUAGE FlexibleContexts #-}

module Parser (
    module ParserJourney.Combinators,
    module ParserJourney.Parser,
    AOCParser,
    runAOCParser
) where

import           Data.Functor.Identity     (Identity (runIdentity))
import           ParserJourney.Combinators
import           ParserJourney.Parser

type AOCParser a = ParserT

runAOCParser :: Identity a -> a
runAOCParser = runIdentity
