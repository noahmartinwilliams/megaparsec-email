{-# LANGUAGE OverloadedStrings #-}
module Text.Megaparsec.Email.Address where

-- https://www.opreto.com/blog/rfc-compliant-email-address-validation/

import Data.Text as T
import Text.Megaparsec.Email.Types
import Data.Set
import Text.Megaparsec
import Text.Megaparsec.Char
import Data.List.NonEmpty

isConsecutive :: Text -> Bool
isConsecutive t | t == T.empty = False
isConsecutive str | (T.length (T.takeWhile (\x -> x == '.') str)) > 1 = True
isConsecutive str = isConsecutive (T.tail str)

emailLocalPartAlphaSpecial :: Parser Char
emailLocalPartAlphaSpecial = (alphaNumChar <|> (choice (Prelude.map (char) "!#$%&'*+/=?^_`{|}~-")))

emailLocalPartUnquoted :: Parser Text
emailLocalPartUnquoted = do
    localPart <- some emailLocalPartAlphaSpecial
    let lbl = "consecutive dots"
    allowedDots <- try (label lbl (T.pack <$> (many (emailLocalPartAlphaSpecial <|> (single '.')))))
    notFollowedBy (single '.')
    let anyConsecutive = isConsecutive allowedDots
        (Just labl) = nonEmpty lbl
        (Just errorMsg) = nonEmpty "no consecutive dots"
    if anyConsecutive 
    then
        failure (Just (Label labl)) (Data.Set.fromList [Tokens errorMsg])
    else
        return (T.concat [T.pack localPart, allowedDots])

