{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | The default rules shipped in "Data.Constraint.Rule.Bool".
--
-- Each case is named after the rule it exercises, and @TypeError@ marks a
-- constraint that the rule leaves to GHC.
module Bool (main) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro, withSimpl)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.GoldenSupport (observe)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

-- | @andBool@ solves @KnownBool (b && c)@.
andDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b && c)
andDefault = isBool

-- | @orBool@ solves @KnownBool (b || c)@.
orDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b || c)
orDefault = isBool

-- | @notBool@ solves @KnownBool (Not b)@.
notDefault ∷ ∀ b. KnownBool b ⇒ IsBool (Not b)
notDefault = isBool

-- | @equalBool@ solves @KnownBool (b == c)@.
equalDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b == c)
equalDefault = isBool

type NotBoolRule = $(ref 'notBool)
{-# ANN type NotBoolRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @notBool@ rule.
notSuppressed ∷ ∀ b. (KnownBool b, NoIntro NotBoolRule) ⇒ IsBool (Not b)
notSuppressed = isBool

-- | An explicitly requested rule still applies under @NoIntro@.
notExplicit ∷ ∀ b. (KnownBool b, NoIntro NotBoolRule) ⇒ IsBool (Not b)
notExplicit = withIntro $(spec 'notBool) (isBool @(Not b))

-- | @ifBool@ rewrites @KnownBool (If b m n)@ into the branch that @b@ selects.
ifBoolDefault ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault = withSimpl $(spec 'ifBool) isBool

-- | @ordCond@ solves @KnownBool (OrdCond o b c d)@ for a known ordering.
ordCondDefault ∷ ∀ o b c d. (KnownBool b, KnownBool c, KnownBool d, KnownOrdering o) ⇒ IsBool (OrdCond o b c d)
ordCondDefault = isBool

-- Phantom evidence targets for the two branches of @If b p q@.
class P a

class Q a

instance P Int

instance Q Int

-- | @ifConstraint@ builds the constraint that @If b p q@ selects.
ifConstraintDefault ∷ ∀ b. (KnownBool b, b ~ 'False ⇒ Q Int, b ~ 'True ⇒ P Int) ⇒ Dict (If b (P Int) (Q Int))
ifConstraintDefault = Dict

main ∷ IO ()
main = do
  observe "andDefault" (andDefault @'True @'False)
  observe "orDefault" (orDefault @'False @'True)
  observe "notDefault" (notDefault @'True)
  observe "equalDefault" (equalDefault @'True @'True)
  observe "notSuppressed" (notSuppressed @'True)
  observe "notExplicit" (notExplicit @'True)
  observe "ifBoolTrue" (ifBoolDefault @'True @'True @'False)
  observe "ifBoolFalse" (ifBoolDefault @'False @'True @'False)
  observe "ordCondLT" (ordCondDefault @'LT @'True @'False @'False)
  observe "ordCondEQ" (ordCondDefault @'EQ @'False @'True @'False)
  observe "ordCondGT" (ordCondDefault @'GT @'False @'False @'True)
  observe "ordCondOther" (ordCondDefault @'LT @'False @'True @'True)
  observe "ifConstraintTrue" (case ifConstraintDefault @'True of Dict → "solved")
  observe "ifConstraintFalse" (case ifConstraintDefault @'False of Dict → "solved")
