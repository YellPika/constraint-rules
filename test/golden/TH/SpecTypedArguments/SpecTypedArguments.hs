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

-- | Regression witness for ISSUES.md 3.5: the variadic @'Spec' a ⇒ 'Spec'
-- (Q Type → a)@ instance advertises supplying a rule's quantified type
-- arguments as typed brackets, and @plusNat@'s goal @'KnownNat' (m + n)@
-- then becomes @'KnownNat' (5 + n)@, which this wanted matches under the
-- caller's @'KnownNat' n@.
--
-- Today the spelling does not elaborate: GHC cannot select the instance
-- because the bracket's quote monad is the variable the instance would
-- fix, and reports @Spec (m Type → ExpQ)@ and @Quote m@ unsolved. The
-- golden records the clean compile the fixture should have once the
-- intended spelling elaborates; the form @spec @(Q Type → Q Exp) 'plusNat
-- [t| (5 ∷ Nat) |]@, which works today, resolves this same wanted under
-- the same flags, including @-dcore-lint@.
plusFive ∷ ∀ n. KnownNat n ⇒ Dict (KnownNat (5 + n))
plusFive = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
