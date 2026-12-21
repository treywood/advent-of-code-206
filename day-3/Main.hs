module Main where

import Data.List (nub, sort, tails)
import Data.Maybe (mapMaybe)
import Text.Megaparsec
import Text.Megaparsec.Char
import Utils

main :: IO ()
main =
    run
        Config
            { parser = points
            , run1 = putShowLn . part1
            , run2 = putShowLn . part2
            }
  where
    points = toPoints <$> sepEndBy (some (oneOf ".#")) newline
    toPoints grid =
        [ (x, y)
        | (x, row) <- zip [0 ..] grid
        , (y, '#') <- zip [0 ..] row
        ]

    pairs cs = [(x, y) | (x : ys) <- tails cs, y <- ys]

    candidates (p1@(x, y), p2@(a, b))
        | x > a = []
        | y >= b = []
        | otherwise = sort [p1, p2, p3, p4]
      where
        p3 = (x + dy, y - dx)
        p4 = (a + dy, b - dx)

        dy = abs (b - y)
        dx = abs (a - x)

    squares cs pair
        | null cands = Nothing
        | all (`elem` cs) cands = Just cands
        | otherwise = Nothing
      where
        cands = candidates pair

    straight ((x, _) : (a, _) : _) = x == a
    straight _ = False

    part1 cs = length $ filter straight $ nub $ mapMaybe (squares cs) (pairs cs)
    part2 cs = length $ nub $ mapMaybe (squares cs) (pairs cs)
