{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Auxiliary module for the @ExponentialDivergentRuleImport@ fixture: an
-- @Intro@ rule whose goal mentions a family that duplicates its argument at
-- every unfolding.
module BushRule (K, bushRule) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Intro))
import Data.Kind (Type)

type family Bush (a ∷ Type) ∷ Type where
  Bush a = Bush (a, a)

class K (a ∷ Type)

{-# ANN bushRule Intro #-}
bushRule ∷ Dict (K (Bush Int))
bushRule = bushRule
