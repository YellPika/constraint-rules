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

-- | Regression witness for ISSUES.md 2.1 (addendum) and the inert-rules note
-- of ISSUES.md 3.1: @lengthTake@ and @lengthDrop@ of "Data.Constraint.Rule.Symbol"
-- are Intro rules whose goals are exactly the constraints below, requested
-- explicitly, so the only thing between them and a solution is matching.
--
-- A wanted @(<=)@ canonicalizes to
-- @Assert (OrdCond (CmpNat …) 'True 'True 'False) (TypeError …)@ — the
-- synonyms expand, and the @Nat@ instance reduces @Compare@ to @CmpNat@ —
-- while the goal as written in the rule's type is an unreduced type-family
-- application. The plugin now canonicalizes an Intro rule's goal the same way
-- canonicalization reduces a wanted, and casts the rule's evidence along the
-- reduction coercion, so both definitions are solved and this fixture
-- compiles cleanly. @lengthDrop@ additionally exercises the case where the
-- canonicalized predicate nests a @+@ inside the comparison.
lengthTakeInert ∷ ∀ (n ∷ Nat) (a ∷ Symbol). Dict (Length (Take n a) <= n)
lengthTakeInert = withIntro $(spec 'lengthTake) Dict

-- | The @lengthDrop@ counterpart of 'lengthTakeInert'.
lengthDropInert ∷ ∀ (n ∷ Nat) (a ∷ Symbol). Dict (Length a <= (Length (Drop n a) + n))
lengthDropInert = withIntro $(spec 'lengthDrop) Dict
