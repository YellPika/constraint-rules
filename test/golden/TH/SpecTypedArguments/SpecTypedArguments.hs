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
import Data.Constraint.Rule.TH (specWith)
import GHC.TypeLits (Nat)
import GHC.TypeNats (KnownNat, type (+))

-- | Witness for ISSUES.md 3.5: quoting a rule with its quantified type
-- arguments supplied as typed brackets. @plusNat@'s goal @'KnownNat'
-- (m + n)@ becomes @'KnownNat' (5 + n)@ with the first argument given,
-- which this wanted matches under the caller's @'KnownNat' n@.
--
-- The arguments arrive through 'specWith' as a concrete @['Q' 'Type']@
-- list. Passing them one by one through the variadic instance the class
-- used to have, @$(spec 'plusNat [t| (5 ∷ Nat) |])@, never elaborates:
-- the instance that would fix the bracket's quote monad is the very
-- instance whose selection needs that monad fixed (the limitation
-- behind GHC proposal #246), so GHC reports @Spec (m Type → ExpQ)@ and
-- @Quote m@ unsolved however the call is annotated.
plusFive ∷ ∀ n. KnownNat n ⇒ Dict (KnownNat (5 + n))
plusFive = withIntro $(specWith 'plusNat [[t|(5 ∷ Nat)|]]) Dict
