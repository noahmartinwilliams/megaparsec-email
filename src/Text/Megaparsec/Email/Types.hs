module Text.Megaparsec.Email.Types where

import Data.Text
import Text.Megaparsec
import Data.Void

type Parser = Parsec Void Text

data EmailAddress = EAddress Text Text deriving(Show, Eq)

