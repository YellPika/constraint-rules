{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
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

module AppTyFallbackRules (C, Solved, fallback) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl))
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

class C (a ∷ Type)

class Solved

instance Solved

-- | A default simplification rule that solves @C (a b)@ once @flipHead@ has
-- either been rejected or stopped matching. Used so the fixture compiles cleanly
-- if the ill-kinded rewrite is rejected rather than emitted.
{-# ANN fallback Simpl #-}
fallback ∷ ∀ (a ∷ Bool → Type) (b ∷ Bool). Dict (C (a b) ~ Solved)
fallback = unsafeCoerce (Dict ∷ Dict (() ~ ()))
