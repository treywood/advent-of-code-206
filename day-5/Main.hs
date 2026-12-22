module Main where

import Control.Applicative
import Data.Char
import Data.List hiding (singleton, union)
import Data.Set (difference, fromList, singleton, toList, union)
import Data.Tuple
import Text.Megaparsec
import Text.Megaparsec.Char
import Utils

data Button
    = Num Int
    | Mul Int
    | Div Int
    | Repl Int Int
    | Oct
    | Bksp
    deriving (Show)

main :: IO ()
main =
    run
        Config
            { parser = sepEndBy button space
            , run1 = putShowLn . part1
            , run2 = putShowLn . part2
            }
  where
    button =
        char '['
            *> choice
                [ integer
                    <**> ( flip Repl
                            <$ string "->"
                            <*> integer
                            <|> pure Num
                         )
                , Mul <$ char '*' <*> integer
                , Div <$ char '/' <*> integer
                , Oct <$ string "oct"
                , Bksp <$ string "bksp"
                ]
            <* char ']'

    part1 buttons = sum $ nub $ map applySeq ops
      where
        applySeq = foldl apply 0
        ops =
            [ [op1, op2, op3]
            | op1 <- buttons
            , op2 <- buttons
            , op3 <- buttons
            ]

    part2 buttons = sum $ go (singleton 0) [0]
      where
        go visited [] = visited
        go visited frontier =
            let
                next = [y | x <- frontier, b <- buttons, let y = apply x b, y <= 9999]
                unseen = fromList next `difference` visited
             in
                go (union visited unseen) (toList unseen)

    apply x (Num y) = (x * 10) + y
    apply x (Mul y) = x * y
    apply x (Div y) = x `div` y
    apply x (Repl a b) = read $ map (\c -> if c == a' then b' else c) (show x)
      where
        a' = intToDigit a
        b' = intToDigit b
    apply x Oct = foldr (\d acc -> acc * 10 + d) 0 (toOctal x)
      where
        toOctal 0 = [0]
        toOctal n = unfoldr step n
          where
            step 0 = Nothing
            step x = Just . swap $ x `quotRem` 8
    apply x Bksp = x `div` 10
