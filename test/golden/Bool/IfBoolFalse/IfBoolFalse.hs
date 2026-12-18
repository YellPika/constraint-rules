{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfBoolFalse (main) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

-- | @ifBool@ rewrites @KnownBool (If b m n)@ into
-- @If b (KnownBool m) (KnownBool n)@, which for a known @b@ is one of the two
-- given dictionaries.
ifBoolDefault ∷ ∀ b m n → (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault b m n = isBool

main ∷ IO ()
main = print (ifBoolDefault False True False)
