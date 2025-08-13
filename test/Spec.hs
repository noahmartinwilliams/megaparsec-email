module Main where

import Text.Megaparsec.Email.Address
import Text.Megaparsec
import Data.Either
import Data.Text as T

test01 :: IO ()
test01 = do
    let input = "noah.martin.williams"
        result = parse emailLocalPartUnquoted "" (T.pack input)
    if (isRight result)
    then do
        let (Right result') = result
        if result' == (T.pack input)
        then
            putStrLn ("Test01 succeeded.")
        else
            putStrLn ("Test01 failed.")
    else do
        let (Left res') = result
        putStrLn (errorBundlePretty res')

main :: IO ()
main = do
    test01
