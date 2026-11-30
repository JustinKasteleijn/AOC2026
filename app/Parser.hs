module Parser (
    module ParserJourney.Combinators,
    module ParserJourney.Parser,
    AOCParser
) where

import           ParserJourney.Combinators
import           ParserJourney.Parser

type AOCParser a = Parser String a
