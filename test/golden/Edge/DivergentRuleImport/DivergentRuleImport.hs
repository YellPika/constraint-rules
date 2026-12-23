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

-- | Witness for ISSUES.md 2.1's addendum: an @Intro@ rule's goal is
-- normalized, unguarded, against the type family environment when the rule is
-- collected. @spinRule@'s goal mentions @Spin@, a family with no normal
-- form, so that normalization never terminates --- it is the one unguarded
-- unbounded traversal in the plugin.
--
-- The expected behavior, recorded here and failing until the traversal is
-- bounded: a rule whose goal cannot be normalized matches nothing and the
-- rest of the module compiles --- @probe@ solves via @plusNat@ and the
-- fixture exits clean. What happens instead: @ghc@ dies during this module's
-- plugin run ("Reduction stack overflow" or a stack-overflow abort,
-- depending on the build's runtime limits; where those limits are large
-- enough to be outrun, the test's ten-second fixture timeout fires first).
-- None of the golden's expected clean output is produced on any of those
-- paths, so this fixture is red on all of them.
probe ∷ Dict (KnownNat (5 + (5 ∷ Nat)))
probe = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
