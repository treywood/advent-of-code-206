module Main where

import Control.Applicative (some)
import Data.Foldable (maximumBy)
import Data.Function (on)
import Data.Map (Map, fromList, (!))
import Text.Megaparsec.Char (alphaNumChar)
import Utils

main :: IO ()
main =
    run
        Config
            { parser = some alphaNumChar
            , run1 = putShowLn . part1
            , run2 = putShowLn . part2
            }
  where
    colors :: Map Char Int
    colors = fromList (zip "roygbv" [0 ..])

    distance x y
        | x' >= y' = 6 + y' - x'
        | otherwise = y' - x'
      where
        y' = colors ! y
        x' = colors ! x

    part1 path = score ("r" ++ path)

    score [] = 0
    score path@(_ : t) = sum $ zipWith distance path t

    slice c = slice' []
      where
        slice' xs (y : ys)
            | y == c = (y, xs ++ ys)
            | otherwise = slice' (xs ++ [y]) ys
        slice' _ [] = error "oops"

    bestPath :: [Char] -> [Char]
    bestPath [] = []
    bestPath (c : []) = [c]
    bestPath (c : cs) = c : bestPath (next : rest)
      where
        (next, rest) = slice i cs
        i = maximumBy (compare `on` distance c) cs

    part2 path = score path'
      where
        path' = bestPath ("r" ++ path)
