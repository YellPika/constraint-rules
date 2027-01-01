{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module OverAppliedResultKindRules (F, Marker, Solved, fallback) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl))
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

-- | A family whose result kind depends on the kind of its first argument.
type family F (a ∷ k) ∷ k → Type

class Marker (a ∷ Type)

class Solved

instance Solved

-- | A default simplification rule that solves @Marker a@ once @flipR@ has
-- either been rejected or stopped matching.
{-# ANN fallback Simpl #-}
fallback ∷ ∀ (a ∷ Type). Dict (Marker a ~ Solved)
fallback = unsafeCoerce (Dict ∷ Dict (() ~ ()))
