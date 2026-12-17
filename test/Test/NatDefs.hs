{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Exercises the default rules shipped in "Data.Constraint.Rule.Nat".
module Test.NatDefs where

import Data.Constraint (Dict (..))
import Data.Constraint.Nat (Gcd, Lcm)
import Data.Constraint.Rule (NoIntro, withIntro, withSimpl)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (CmpNat, Div, KnownNat, Mod, natVal, type (*), type (+), type (-), type (<=), type (<=?))
import Numeric.Natural (Natural)

-- | Convert an ordering singleton to a runtime ordering.
toOrdering ∷ IsOrdering o → Ordering
toOrdering IsLT = LT
toOrdering IsEQ = EQ
toOrdering IsGT = GT

-- | Default @plusNat@.
natPlus ∷ ∀ x. KnownNat x ⇒ Natural
natPlus = natVal (Proxy @(x + 5))

-- | Explicitly requested @plusNat@ with two symbolic operands.
natPlus₂ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Natural
natPlus₂ = withIntro $(spec 'plusNat) (natVal (Proxy @(m + n)))

-- | Default @timesNat@.
natTimes ∷ ∀ x. KnownNat x ⇒ Natural
natTimes = natVal (Proxy @(x * 5))

-- | Default @minusNat@.
natMinus ∷ ∀ x. (3 <= x, KnownNat x) ⇒ Natural
natMinus = natVal (Proxy @(x - 3))

-- | Default @divNat@.
natDiv ∷ ∀ x. KnownNat x ⇒ Natural
natDiv = natVal (Proxy @(Div x 3))

-- | Default @modNat@.
natMod ∷ ∀ x. KnownNat x ⇒ Natural
natMod = natVal (Proxy @(Mod x 3))

-- | Default @lcmNat@.
natLcm ∷ ∀ x. KnownNat x ⇒ Natural
natLcm = natVal (Proxy @(Lcm x 6))

-- | Default @gcdNat@.
natGcd ∷ ∀ x. KnownNat x ⇒ Natural
natGcd = natVal (Proxy @(Gcd x 6))

-- | Default @cmpNat@, observed as an 'Ordering'.
natCmp ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Ordering
natCmp = toOrdering (isOrdering @(CmpNat m n))

-- | Default @ordCond@ together with @cmpNat@.
natLeq ∷ ∀ x. KnownNat x ⇒ IsBool (x <=? 5)
natLeq = isBool

-- | Default @equalNat@.
natEq ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
natEq = isBool

-- | Default @ifNat@.
natIf ∷ ∀ b m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf = withSimpl $(spec 'ifNat) Dict

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @equalNat@ rule.
natEqSuppressed ∷ (KnownNat x, NoIntro EqualNatRule) ⇒ IsBool (x == 5)
natEqSuppressed = isBool
