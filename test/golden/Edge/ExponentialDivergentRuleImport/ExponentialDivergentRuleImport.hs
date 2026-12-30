{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module ExponentialDivergentRuleImport (probe) where

import BushRule (K, bushRule)
import Data.Constraint (Dict (Dict))
import Data.Constraint.Nat ()
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.Nat (plusNat)
import Data.Constraint.Rule.TH (spec)
import GHC.TypeNats (KnownNat, Nat, type (+))

-- | Witness that a rule goal mentioning a divergent family whose unfolding
-- duplicates its argument (@Bush a = Bush (a, a)@) is normalized within a
-- deterministic bound so the rule is treated as inert and compilation finishes
-- instead of traversing an exponentially growing type.
probe ∷ ∀ (n ∷ Nat). KnownNat n ⇒ Dict (KnownNat (5 + n))
probe = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
