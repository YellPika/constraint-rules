{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | The same imports as in "ImportsWithRule", except that the import list for
-- "Data.Constraint.Rule.Bool" names only the classes. @ordCond@ is not among
-- the names in scope, so it is not collected and @KnownBool (x <=? 5)@ is left
-- for GHC, which cannot solve it.
module ImportsWithoutRule (main) where

import Control.Exception (SomeException (SomeException), evaluate, try)
import Data.Constraint.Rule.Bool (IsBool, KnownBool (..))
import Data.Constraint.Rule.Nat (cmpNat)
import Data.Typeable (typeOf)
import GHC.TypeNats (KnownNat, type (<=?))

observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ←
    try @SomeException
      ( do
          x ← evaluate action
          evaluate (force (label ++ ": " ++ show x))
      )
  putStrLn $ case r of
    Right line → line
    Left (SomeException e) → label ++ ": " ++ show (typeOf e)
 where
  force ∷ String → String
  force line = length line `seq` line

leq ∷ ∀ x. KnownNat x ⇒ IsBool (x <=? 5)
leq = isBool

main ∷ IO ()
main = do
  observe "leqTrue" (leq @3)
  observe "leqFalse" (leq @7)
