{-# LANGUAGE FlexibleContexts #-}

module Parser (
    module ParserJourney.Combinators,
    module ParserJourney.Parser,
    AOCParser,
    runAOCParser
) where

import           Data.Functor.Identity     (Identity (runIdentity))
import           ParserJourney.Combinators
import           ParserJourney.Parsable    (Parsable (Elem))
import           ParserJourney.Parser
import           ParserJourney.ParserError (ParserError)
import           ParserJourney.ParserInput (Positioned)

type AOCParser a = Parser String a

runAOCParser :: Identity a -> a
runAOCParser = runIdentity
