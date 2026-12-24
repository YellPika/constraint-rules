{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module DivergentRuleImport (probe) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Nat ()
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.Nat (plusNat)
import Data.Constraint.Rule.TH (spec)
import GHC.TypeNats (KnownNat, Nat, type (+))
import RuleWithDivergentGoal (spinRule)

-- | Witness for ISSUES.md 2.6: an @Intro@ rule's goal is normalized against
-- the type family environment when the rule is collected, with a bounded
-- step budget. @spinRule@'s goal mentions @Spin@, a family with no normal
-- form, so normalization exceeds the budget and the rule is treated as inert.
--
-- The golden records the expected behavior: the rule matches nothing and the
-- rest of the module compiles --- @probe@ solves the open goal via @plusNat@
-- and the fixture exits clean.
probe ∷ ∀ (n ∷ Nat). KnownNat n ⇒ Dict (KnownNat (5 + n))
probe = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
