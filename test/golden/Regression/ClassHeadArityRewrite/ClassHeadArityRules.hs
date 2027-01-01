{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}

module ClassHeadArityRules (C, Solved, fallback) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl))
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

class C (a ∷ Type)

class Solved

instance Solved

-- | A default simplification rule that solves @C a@ once @flipCD@ has either
-- been rejected or stopped matching.
{-# ANN fallback Simpl #-}
fallback ∷ ∀ (a ∷ Type). Dict (C a ~ Solved)
fallback = unsafeCoerce (Dict ∷ Dict (() ~ ()))
