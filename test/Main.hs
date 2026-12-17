{-# LANGUAGE UnicodeSyntax #-}

module Main (main) where

import Golden (goldenTests)
import Test.Tasty (defaultMain)

main ∷ IO ()
main = goldenTests >>= defaultMain
