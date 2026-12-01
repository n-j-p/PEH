module Main where

import Set

n :: Integer
n = 100

s :: Set Integer
s = fromList ([ m^k | m <- [2..n], k <- [2..n] ])

main = do
    putStrLn $ show (len s)