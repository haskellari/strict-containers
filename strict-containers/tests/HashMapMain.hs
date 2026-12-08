module Main (main) where

import qualified Properties.HashMapStrict
import Test.Tasty (defaultMain)

main :: IO ()
main = defaultMain Properties.HashMapStrict.tests
