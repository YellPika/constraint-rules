{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}

module Data.Constraint.Rule.Nat where

import Data.Constraint (Dict (..), evidence)
import Data.Constraint.Nat (Gcd, Lcm)
import qualified Data.Constraint.Nat as Nat
import Data.Constraint.Rule (RuleUsage (..))
import Data.Constraint.Rule.Bool (KnownBool, KnownOrdering (..))
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (
  CmpNat,
  Div,
  KnownNat,
  Mod,
  natVal,
  type (*),
  type (+),
  type (-),
  type (<=),
 )
import Unsafe.Coerce (unsafeCoerce)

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

{-# ANN ifNat Simpl #-}
ifNat ∷ Dict (KnownNat (If b m n) ~ If b (KnownNat m) (KnownNat n))
ifNat = unsafeCoerce (Dict ∷ Dict (a ~ a))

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
