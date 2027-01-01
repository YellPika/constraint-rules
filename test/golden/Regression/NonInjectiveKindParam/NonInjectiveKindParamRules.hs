{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module NonInjectiveKindParamRules (TagA (..), K, F, C, Solved, fallback) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl))
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

data TagA = A

-- | An open, non-injective kind family.
type family K (a ∷ Type) ∷ Type

type family F (a ∷ Type) ∷ K a

class C (k ∷ Type) (a ∷ K k)

class Solved

instance Solved

-- | A default simplification rule that solves @C Bool a@ once @flipF@ has
-- either been rejected or stopped matching.
{-# ANN fallback Simpl #-}
fallback ∷ ∀ (a ∷ K Bool). Dict (C Bool a ~ Solved)
fallback = unsafeCoerce (Dict ∷ Dict (() ~ ()))
