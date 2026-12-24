{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module UserEqualityWitnesses (oneHop, twoHop, twoHopReversed) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Nat ()
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.Nat (plusNat)
import Data.Constraint.Rule.TH (spec)
import GHC.TypeNats (KnownNat, Nat, type (+))

-- | Regression witness for ISSUES.md 2.1: user-supplied equalities enter the
-- plugin's equivalence classes as real (non-reflexive) coercions, which the
-- class merge composes and the evidence cast then transports. @plusNat@'s
-- second premise is matched against the @'KnownNat' x@ given through a class
-- of classes that has been merged across the user equalities, so every
-- hop's witness must be composed correctly and in the right order --- a
-- mispaired composition shows up as a @-dcore-lint@ failure, and a missed
-- transitive merge as a deferred @'Dict'@ warning.
--
-- The golden records that all three spellings solve cleanly.
oneHop ∷ ∀ x y. (KnownNat x, x ~ y) ⇒ Dict (KnownNat (5 + y))
oneHop = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict

twoHop ∷ ∀ x y z. (KnownNat x, x ~ y, y ~ z) ⇒ Dict (KnownNat (5 + z))
twoHop = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict

-- | The same chain traversed in the opposite direction: the known constraint
-- is at the far end and the equalities point back toward it. This exercises
-- the merge and witness composition in the opposite direction.
twoHopReversed ∷ ∀ x y z. (KnownNat z, y ~ x, z ~ y) ⇒ Dict (KnownNat (5 + x))
twoHopReversed = withIntro $(spec 'plusNat [t|(5 ∷ Nat)|]) Dict
