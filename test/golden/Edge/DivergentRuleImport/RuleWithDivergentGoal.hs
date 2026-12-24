{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Auxiliary module for the @DivergentRuleImport@ fixture: a rule whose goal
-- mentions a type family with no normal form.
--
-- The rule must live in an imported module because the plugin collects rules
-- from imported scope only; a locally declared annotated rule is filtered out
-- and never normalized. The self-recursive definition keeps this module's own
-- compilation from reducing @Spin@ --- only the plugin's unguarded goal
-- normalization does.
module RuleWithDivergentGoal (Spin, spinRule) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Intro))
import GHC.TypeNats (KnownNat, Nat, type (+))

-- | Every unfolding of @Spin@ is a strictly larger type, so normalizing any
-- type that mentions it does not terminate.
type family Spin ∷ Nat where
  Spin = 1 + Spin

{-# ANN spinRule Intro #-}
spinRule ∷ Dict (KnownNat Spin)
spinRule = spinRule
