{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}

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
import Data.Constraint.Nat hiding (divNat, gcdNat, lcmNat, minusNat, modNat, plusNat, timesNat)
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
plusNat = evidence (Nat.plusNat @m @n)

{-# ANN minusNat Intro #-}
minusNat ∷ ∀ m n. (KnownNat m, KnownNat n, n <= m) ⇒ Dict (KnownNat (m - n))
minusNat = evidence (Nat.minusNat @m @n)

{-# ANN timesNat Intro #-}
timesNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m * n))
timesNat = evidence (Nat.timesNat @m @n)

{-# ANN divNat Intro #-}
divNat ∷ ∀ m n. (1 <= n, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (Div m n))
divNat = evidence (Nat.divNat @m @n)

{-# ANN modNat Intro #-}
modNat ∷ ∀ m n. (1 <= n, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (Mod m n))
modNat = evidence (Nat.modNat @m @n)

{-# ANN lcmNat Intro #-}
lcmNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (Lcm m n))
lcmNat = evidence (Nat.lcmNat @m @n)

{-# ANN gcdNat Intro #-}
gcdNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (Gcd m n))
gcdNat = evidence (Nat.gcdNat @m @n)

-- | @KnownNat@ for @If b m n@. The rewrite is discharged by @ifConstraint@,
-- which is why this module re-exports it, and it needs @KnownBool b@ to be
-- available, since only that says which branch the equality holds for. Proved
-- by that case analysis rather than coerced.
{-# ANN ifNat Simpl #-}
ifNat ∷ ∀ b m n. KnownBool b ⇒ Dict (KnownNat (If b m n) ~ If b (KnownNat m) (KnownNat n))
ifNat = case isBool @b of
  IsTrue → Dict
  IsFalse → Dict

-- | @KnownOrdering@ for @CmpNat@.
{-# ANN cmpNat Intro #-}
cmpNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownOrdering (CmpNat m n))
cmpNat = knownOrdering (compare (natVal @m Proxy) (natVal @n Proxy))

{-# ANN equalNat Intro #-}
equalNat ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownBool (m == n))
equalNat = knownBool (natVal @m Proxy == natVal @n Proxy)

-- | Construct a @KnownBool@ dictionary from a runtime boolean.
knownBool ∷ ∀ b. Bool → Dict (KnownBool b)
knownBool b =
  if b
    then unsafeCoerce (Dict ∷ Dict (KnownBool 'True))
    else unsafeCoerce (Dict ∷ Dict (KnownBool 'False))

-- | Construct a @KnownOrdering@ dictionary from a runtime ordering.
knownOrdering ∷ ∀ o. Ordering → Dict (KnownOrdering o)
knownOrdering o = case o of
  LT → unsafeCoerce (Dict ∷ Dict (KnownOrdering 'LT))
  EQ → unsafeCoerce (Dict ∷ Dict (KnownOrdering 'EQ))
  GT → unsafeCoerce (Dict ∷ Dict (KnownOrdering 'GT))
