{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module SpecTypedArguments (plusFive) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.Nat (plusNat)
import Data.Constraint.Rule.TH (spec)
import GHC.TypeLits (Nat)
import GHC.TypeNats (KnownNat, type (+))

-- | Witness for ISSUES.md 3.5: quoting a rule with its quantified type
-- arguments supplied as typed brackets. @plusNat@'s goal @'KnownNat'
-- (m + n)@ becomes @'KnownNat' (5 + n)@ with the first argument given,
-- which this wanted matches under the caller's @'KnownNat' n@.
--
-- Elaboration is the part at risk: an instance head that fixes the
-- quote monad of the bracket argument, @Spec (Q Type → a)@ as this
-- class once had, is never selected, and GHC reports @Spec (m Type →
-- ExpQ)@ and @Quote m@ unsolved however the call is annotated. The
-- variadic instance now carries its own monad variable pinned by a
-- @m ~ Q@ equality in its context, which elaborates, and the golden
-- records that the supplied argument reaches the plugin: the goal,
-- instantiated to @KnownNat (5 + n)@, solves and the evidence lints.
plusFive ∷ ∀ n. KnownNat n ⇒ Dict (KnownNat (5 + n))
plusFive = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
