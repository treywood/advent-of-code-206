module Main where

import Control.Applicative (some)
import Data.List (sortOn)
import Data.Map (Map, empty, insertWith, toList)
import Data.Ord (Down (..))
import Text.Megaparsec.Char (newline)
import Utils

main :: IO ()
main =
    run $
        Config
            { parser = some (integer <* newline)
            , run1 = putShowLn . part1
            , run2 = putShowLn . part2
            }
  where
    count :: Map Int Int -> Int -> Map Int Int
    count ns n = insertWith (+) n 1 ns

    ans = product . map fst . take 3
    counted = toList . foldl count empty

    part1 = ans . (sortOn (Down . snd)) . counted
    part2 = ans . (sortOn snd) . counted
