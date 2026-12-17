{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Exercises @Deriv@ rules, including default rules and @NoDeriv@
-- suppression.
module Test.DerivDefs where

import Data.Constraint.Rule (NoDeriv, ignoreDeriv, withDeriv)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Test.DerivRules

-- | A @Deriv@ rule must be able to fill a wanted constraint.
explicitWanteds ∷ ∀ a. Source a ⇒ Int
explicitWanteds = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | A @Deriv@ rule with no pending wanted constraint must still type check.
noWanteds ∷ ∀ a. Source a ⇒ ()
noWanteds = withDeriv $(spec 'deriveTarget) ()

-- | Annotated @Deriv@ rules from an imported module apply by default.
defaultWanteds ∷ ∀ a. Source a ⇒ Int
defaultWanteds = targetVal @a

-- | Multiple default @Deriv@ rules can fire.
multipleDefaults ∷ ∀ a. Source a ⇒ (Int, Int)
multipleDefaults = (targetVal @a, otherVal @a)

type DeriveTargetRule = $(ref 'deriveTarget)
{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | @NoDeriv@ suppresses the matching default rule.
suppressed ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Int
suppressed = targetVal @a

-- | An explicitly requested @Deriv@ rule still applies under @NoDeriv@.
explicitUnderNoDeriv ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Int
explicitUnderNoDeriv = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | Explicitly requesting a rule overrides @ignoreDeriv@.
--
-- Note that a merely local @ignoreDeriv@ cannot suppress a @Deriv@ rule: the
-- plugin fires derivation rules as soon as the @Ignore@ constraint is not yet
-- among the givens, so suppression must come from a signature (the @NoDeriv@
-- case above) to be effective.
explicitUnderIgnoreDeriv ∷ ∀ a. Source a ⇒ Int
explicitUnderIgnoreDeriv =
  ignoreDeriv (Proxy @DeriveTargetRule) $
    withDeriv $(spec 'deriveTarget) (targetVal @a)
