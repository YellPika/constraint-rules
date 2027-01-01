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

module KindParamCastMismatchRules (D (..), G, C, Solved, fallback) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl))
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

-- | An injective kind constructor.
data D (b ∷ Bool) = MkD

-- | A family whose result kind depends on @b@.
type family G (b ∷ Bool) ∷ D b

-- | A class parameterised by a kind function @f@ whose argument @b@ determines
-- the kind of @a@.
class C (f ∷ Bool → Type) (b ∷ Bool) (a ∷ f b)

class Solved

instance Solved

-- | A default simplification rule that solves @C f b a@ once @flipG@ has
-- either been rejected or stopped matching.
{-# ANN fallback Simpl #-}
fallback ∷ ∀ (f ∷ Bool → Type) (b ∷ Bool) (a ∷ f b). Dict (C f b a ~ Solved)
fallback = unsafeCoerce (Dict ∷ Dict (() ~ ()))
