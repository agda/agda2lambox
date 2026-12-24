module Main (main) where

import Agda.Main ( runAgda )

import Agda2Lambox.Backend ( agda2lambox )

main :: IO ()
main = runAgda [agda2lambox]
