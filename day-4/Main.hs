module Main where

import Data.List.Extra (chunksOf)
import Text.Megaparsec
import Text.Megaparsec.Char
import Utils

main :: IO ()
main =
    run
        Config
            { parser = sepEndBy (some $ oneOf "roygbv?") newline
            , run1 = putShowLn . part1
            , run2 = putShowLn . part2
            }
  where
    score = length <$> head . candidates

    candidates str =
        [ w
        | x <- [1 .. length str]
        , let w = fit str x
        , 'x' `notElem` w
        ]

    fit str s = until ('?' `notElem`) fit' (replicate s '?')
      where
        fit' acc = foldl' overlay acc (chunksOf s str)
        overlay acc window = map apply (zip acc (window ++ repeat '?'))

        apply ('?', '?') = '!'
        apply ('?', w) = w
        apply (w, '?') = w
        apply ('!', w) = w
        apply (w, '!') = w
        apply (a, w)
            | a == w = a
            | otherwise = 'x'

    part1 = sum . map score

    part2 = score . concat
