module Main where

import Utils

main :: IO ()
main =
    run $
        Config
            { parser = fail "TODO: implement day 1 parser"
            , run1 = const (pure ())
            , run2 = const (pure ())
            }
