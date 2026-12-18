{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | @Deriv@ rules: deriving a constraint that solves a wanted one, deriving
-- when there is nothing to solve, and @NoDeriv@ suppression.
module Deriv (main) where

import Data.Constraint.Rule (NoDeriv, ignoreDeriv, withDeriv)
import Data.Constraint.Rule.TH (ref, spec)
import Data.GoldenSupport (observe)
import Data.Proxy (Proxy (Proxy))
import Rules

type DeriveTargetRule = $(ref 'deriveTarget)
{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | An explicitly requested @Deriv@ rule fills a wanted constraint.
explicitWanted ∷ ∀ a. Source a ⇒ Int
explicitWanted = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | A @Deriv@ rule is applied even when no wanted constraint is waiting for it.
-- This is a smoke test for the round that has nothing to do: nothing observable
-- depends on the rule having fired, so the case would print @()@ either way.
noWanteds ∷ ∀ a. Source a ⇒ ()
noWanteds = withDeriv $(spec 'deriveTarget) ()

-- | An imported @Deriv@ rule applies by default.
defaultWanted ∷ ∀ a. Source a ⇒ Int
defaultWanted = targetVal @a

-- | More than one default @Deriv@ rule can fire.
multipleDefaults ∷ ∀ a. Source a ⇒ (Int, Int)
multipleDefaults = (targetVal @a, otherVal @a)

-- | @NoDeriv@ suppresses the matching default rule.
suppressed ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Int
suppressed = targetVal @a

-- | An explicitly requested @Deriv@ rule still applies under @NoDeriv@.
explicitUnderNoDeriv ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Int
explicitUnderNoDeriv = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | A locally introduced @ignoreDeriv@ does not suppress the default rule: the
-- plugin fires derivation rules as soon as it sees a round with no wanted
-- constraints, which can happen before the @Ignore@ constraint reaches the
-- givens, so the fact is derived anyway. Suppression has to come from a
-- signature, as in @suppressed@ above.
ignoreDerivDoesNotSuppress ∷ ∀ a. Source a ⇒ Int
ignoreDerivDoesNotSuppress =
  ignoreDeriv (Proxy @DeriveTargetRule) (targetVal @a)

-- | Requesting the rule explicitly works under @ignoreDeriv@.
explicitUnderIgnoreDeriv ∷ ∀ a. Source a ⇒ Int
explicitUnderIgnoreDeriv =
  ignoreDeriv (Proxy @DeriveTargetRule) $
    withDeriv $(spec 'deriveTarget) (targetVal @a)

main ∷ IO ()
main = do
  observe "explicitWanted" (explicitWanted @Int)
  observe "noWanteds" (noWanteds @Int)
  observe "defaultWanted" (defaultWanted @Int)
  observe "multipleDefaults" (multipleDefaults @Int)
  observe "suppressed" (suppressed @Int)
  observe "explicitUnderNoDeriv" (explicitUnderNoDeriv @Int)
  observe "ignoreDerivDoesNotSuppress" (ignoreDerivDoesNotSuppress @Int)
  observe "explicitUnderIgnoreDeriv" (explicitUnderIgnoreDeriv @Int)
