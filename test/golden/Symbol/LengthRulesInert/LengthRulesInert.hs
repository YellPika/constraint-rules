{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module LengthRulesInert (lengthTakeInert, lengthDropInert) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.Symbol (lengthDrop, lengthTake)
import Data.Constraint.Rule.TH (spec)
import Data.Constraint.Symbol (Drop, Length, Take)
import GHC.TypeLits (Nat, Symbol, type (<=))
import GHC.TypeNats (type (+))

-- | Witness for ISSUES.md 2.1 (addendum), as it stands for the shipped
-- @lengthTake@ and @lengthDrop@ rules of "Data.Constraint.Rule.Symbol"
-- (ISSUES.md 3.1: both parse, are recorded as Intro rules, and remain inert;
-- ISSUES.md 3.3: no fixture recorded that any more). The rules' goals are
-- exactly the constraints below, and they are requested explicitly, so the
-- only thing between them and a solution is matching.
--
-- It fails because a wanted @(<=)@ canonicalizes to
-- @Assert (OrdCond (CmpNat …) 'True 'True 'False) (TypeError …)@ — the
-- synonyms expand, and the @Nat@ instance reduces @Compare@ to @CmpNat@, a
-- type-family step the syntactic matcher never performs — so the wanted
-- arrives as an irreducible @CIrredCan@ whose canonical form the matcher
-- never reduces back into the shape of a rule goal. Both definitions
-- therefore stay unsolved and are deferred type errors, while the golden
-- records the clean compile these two definitions should produce; this
-- fixture fails until the matching work of 2.1 lands.
lengthTakeInert ∷ ∀ (n ∷ Nat) (a ∷ Symbol) → Dict (Length (Take n a) <= n)
lengthTakeInert = withIntro $(spec 'lengthTake) Dict

-- | The same limitation for @lengthDrop@, whose goal additionally nests a
-- @+@ inside the @Assert@ predicate.
lengthDropInert ∷ ∀ (n ∷ Nat) (a ∷ Symbol) → Dict (Length a <= (Length (Drop n a) + n))
lengthDropInert = withIntro $(spec 'lengthDrop) Dict
