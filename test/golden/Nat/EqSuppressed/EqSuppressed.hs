{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module EqSuppressed (main) where

import Data.Constraint (Dict (Dict), withDict)
import Data.Constraint.Nat (Gcd, Lcm)
import Data.Constraint.Rule (NoIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Constraint.Rule.TH (ref)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (CmpNat, Div, KnownNat, Mod, natVal, type (*), type (+), type (-), type (<=), type (<=?))
import Numeric.Natural (Natural)

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @equalNat@ rule.
natEqSuppressed ∷ ∀ x → (KnownNat x, NoIntro EqualNatRule) ⇒ IsBool (x == 5)
natEqSuppressed x = isBool

main ∷ IO ()
main = print (natEqSuppressed 5)
