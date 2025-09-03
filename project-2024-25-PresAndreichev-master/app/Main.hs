module Main where

import System.Environment (getArgs)
import Lib (Mode(..), runWordle)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ("assistant":rest) -> runWordle Assistant rest
    ("game":rest)      -> runWordle Play rest
    _                  -> putStrLn "Използвай: game|assistant --len N --dict FILE"
