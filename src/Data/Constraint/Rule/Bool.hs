{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Bool (
  IsBool (IsTrue, IsFalse),
  boolCases,
  KnownBool (isBool),
  IsOrdering (IsLT, IsEQ, IsGT),
  KnownOrdering (isOrdering),
  ordCond,
  ifConstraint,
  ifBool,
  andBool,
  orBool,
  notBool,
  equalBool,
) where

import Data.Constraint
import Data.Constraint.Rule
import Data.Type.Bool
import Data.Type.Equality
import Data.Type.Ord

-- | A singleton for a promoted 'Bool'.
data IsBool b where
  IsTrue ∷ IsBool 'True
  IsFalse ∷ IsBool 'False

deriving instance Eq (IsBool b)
deriving instance Ord (IsBool b)
deriving instance Show (IsBool b)

instance TestEquality IsBool where
  testEquality IsTrue IsTrue = Just Refl
  testEquality IsFalse IsFalse = Just Refl
  testEquality _ _ = Nothing

instance HasDict (KnownBool a) (IsBool a) where
  evidence IsTrue = Dict
  evidence IsFalse = Dict

-- | A class for singling out a promoted 'Bool'.
class KnownBool b where isBool ∷ IsBool b

instance KnownBool 'True where isBool = IsTrue
instance KnownBool 'False where isBool = IsFalse

-- | Dispatch on a promoted 'Bool' through its 'KnownBool' singleton.
boolCases ∷ ∀ b r. KnownBool b ⇒ (b ~ 'True ⇒ r) → (b ~ 'False ⇒ r) → r
boolCases t f = case isBool @b of
  IsTrue → t
  IsFalse → f

-- | A singleton for a promoted 'Ordering'.
data IsOrdering o where
  IsLT ∷ IsOrdering 'LT
  IsEQ ∷ IsOrdering 'EQ
  IsGT ∷ IsOrdering 'GT

deriving instance Eq (IsOrdering o)
deriving instance Ord (IsOrdering o)
deriving instance Show (IsOrdering o)

instance TestEquality IsOrdering where
  testEquality IsLT IsLT = Just Refl
  testEquality IsEQ IsEQ = Just Refl
  testEquality IsGT IsGT = Just Refl
  testEquality _ _ = Nothing

instance HasDict (KnownOrdering o) (IsOrdering o) where
  evidence IsLT = Dict
  evidence IsEQ = Dict
  evidence IsGT = Dict

-- | A class for singling out a promoted 'Ordering'.
class KnownOrdering o where isOrdering ∷ IsOrdering o

instance KnownOrdering 'LT where isOrdering = IsLT
instance KnownOrdering 'EQ where isOrdering = IsEQ
instance KnownOrdering 'GT where isOrdering = IsGT

-- | @KnownBool@ for @OrdCond@.
{-# ANN ordCond Intro #-}
ordCond ∷ ∀ o b c d. (KnownBool b, KnownBool c, KnownBool d, KnownOrdering o) ⇒ Dict (KnownBool (OrdCond o b c d))
ordCond =
  case isOrdering @o of
    IsLT → Dict
    IsEQ → Dict
    IsGT → Dict

{-# ANN ifConstraint Intro #-}
ifConstraint ∷ ∀ b p q. (KnownBool b, b ~ 'False ⇒ q, b ~ 'True ⇒ p) ⇒ Dict (If b p q)
ifConstraint = boolCases @b Dict Dict

-- | @KnownBool@ for @If b m n@. Demands @KnownBool b@, because with no
-- singleton for the condition neither branch can be picked out.
{-# ANN ifBool Simpl #-}
ifBool ∷ ∀ b m n. KnownBool b ⇒ Dict (KnownBool (If b m n) ~ If b (KnownBool m) (KnownBool n))
ifBool = boolCases @b Dict Dict

{-# ANN andBool Intro #-}
andBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b && c))
andBool = boolCases @b Dict Dict

{-# ANN orBool Intro #-}
orBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b || c))
orBool = boolCases @b Dict Dict

{-# ANN notBool Intro #-}
notBool ∷ ∀ b. KnownBool b ⇒ Dict (KnownBool (Not b))
notBool = boolCases @b Dict Dict

{-# ANN equalBool Intro #-}
equalBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b == c))
equalBool = boolCases @b (boolCases @c Dict Dict) (boolCases @c Dict Dict)
