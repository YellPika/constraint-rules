{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Bool (
  IsBool (IsTrue, IsFalse),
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
ifConstraint =
  case isBool @b of
    IsTrue → Dict
    IsFalse → Dict

-- | @KnownBool@ for @If b m n@. Needs @KnownBool b@ to say which branch the
-- equality holds for, and is proved by that case analysis rather than coerced.
-- The rule that discharges the rewritten goal, @ifConstraint@, is exported from
-- this very module, so no re-export is needed to make @ifBool@ usable.
{-# ANN ifBool Simpl #-}
ifBool ∷ ∀ b m n. KnownBool b ⇒ Dict (KnownBool (If b m n) ~ If b (KnownBool m) (KnownBool n))
ifBool = case isBool @b of
  IsTrue → Dict
  IsFalse → Dict

{-# ANN andBool Intro #-}
andBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b && c))
andBool =
  case isBool @b of
    IsTrue → Dict
    IsFalse → Dict

{-# ANN orBool Intro #-}
orBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b || c))
orBool =
  case isBool @b of
    IsTrue → Dict
    IsFalse → Dict

{-# ANN notBool Intro #-}
notBool ∷ ∀ b. KnownBool b ⇒ Dict (KnownBool (Not b))
notBool =
  case isBool @b of
    IsTrue → Dict
    IsFalse → Dict

{-# ANN equalBool Intro #-}
equalBool ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ Dict (KnownBool (b == c))
equalBool =
  case (isBool @b, isBool @c) of
    (IsTrue, IsTrue) → Dict
    (IsFalse, IsTrue) → Dict
    (IsTrue, IsFalse) → Dict
    (IsFalse, IsFalse) → Dict
