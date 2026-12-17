{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Annotated rules imported by "Test.DerivDefs" so that the plugin sees them
-- as default rules.
module Test.DerivRules where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule

class Source a where
  sourceTarget ∷ Dict (Target a)
  sourceOther ∷ Dict (Other a)

class Target a where
  targetVal ∷ Int

class Other a where
  otherVal ∷ Int

instance Source Int where
  sourceTarget = Dict
  sourceOther = Dict

instance Target Int where
  targetVal = 1

instance Other Int where
  otherVal = 2

{-# ANN deriveTarget Deriv #-}
deriveTarget ∷ ∀ a. Source a ⇒ Dict (Target a)
deriveTarget = sourceTarget @a

{-# ANN deriveOther Deriv #-}
deriveOther ∷ ∀ a. Source a ⇒ Dict (Other a)
deriveOther = sourceOther @a
