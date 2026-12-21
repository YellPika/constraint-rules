{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module WithRuleLeqFalse (main) where

import Data.Constraint.Rule.Bool (IsBool, KnownBool (..), ordCond)
import Data.Constraint.Rule.Nat (cmpNat)
import GHC.TypeNats (KnownNat, type (<=?))

leq ∷ ∀ x → KnownNat x ⇒ IsBool (x <=? 5)
leq x = isBool

main ∷ IO ()
main = print (leq 7)
