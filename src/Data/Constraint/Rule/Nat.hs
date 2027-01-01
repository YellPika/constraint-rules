{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Data.Constraint.Rule.Nat (
  plusNat,
  minusNat,
  timesNat,
  divNat,
  modNat,
  lcmNat,
  gcdNat,
  ifNat,
  -- | Re-exported because @ifNat@'s rewrite lands in a shape that only this
  -- rule can discharge, and default rules are collected by name scope, so
  -- importing "Data.Constraint.Rule.Nat" has to bring it in for @ifNat@ to be
  -- of any use. See @Nat/IfNatOnly@.
  ifConstraint,
  KnownBool,
  cmpNat,
  equalNat,
) where

import Data.Constraint
import qualified Data.Constraint.Nat as Nat
import Data.Constraint.Rule
import Data.Constraint.Rule.Bool
import Data.Proxy
import Data.Type.Bool
import Data.Type.Equality
import GHC.TypeNats hiding (cmpNat)
import Unsafe.Coerce

{-# ANN plusNat Intro #-}
plusNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
plusNat = evidence (Nat.plusNat @m)

{-# ANN minusNat Intro #-}
minusNat ∷ ∀ m n. (KnownNat m, KnownNat n, n <= m) ⇒ Dict (KnownNat (m - n))
minusNat = evidence (Nat.minusNat @m)

{-# ANN timesNat Intro #-}
timesNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m * n))
timesNat = evidence (Nat.timesNat @m @n)

{-# ANN divNat Intro #-}
divNat ∷ ∀ m n. (1 <= n, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m `Div` n))
divNat = evidence (Nat.divNat @m @n)

{-# ANN modNat Intro #-}
modNat ∷ ∀ m n. (1 <= n, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m `Mod` n))
modNat = evidence (Nat.modNat @m @n)

{-# ANN lcmNat Intro #-}
lcmNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m `Nat.Lcm` n))
lcmNat = evidence (Nat.lcmNat @m @n)

{-# ANN gcdNat Intro #-}
gcdNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m `Nat.Gcd` n))
gcdNat = evidence (Nat.gcdNat @m @n)

-- | @KnownNat@ for @If b m n@. Demands @KnownBool b@, because with no
-- singleton for the condition neither branch can be picked out.
{-# ANN ifNat Simpl #-}
ifNat ∷ ∀ b m n. KnownBool b ⇒ Dict (KnownNat (If b m n) ~ If b (KnownNat m) (KnownNat n))
ifNat = boolCases @b Dict Dict

unsafeEvidence = unsafeCoerce . evidence

-- | @KnownOrdering@ for @CmpNat@.
{-# ANN cmpNat Intro #-}
cmpNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownOrdering (m `CmpNat` n))
cmpNat = case natVal @m Proxy `compare` natVal @n Proxy of
  LT → unsafeEvidence IsLT
  EQ → unsafeEvidence IsEQ
  GT → unsafeEvidence IsGT

{-# ANN equalNat Intro #-}
equalNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownBool (m == n))
equalNat =
  if natVal @m Proxy == natVal @n Proxy
    then unsafeEvidence IsTrue
    else unsafeEvidence IsFalse
