{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IgnoreDerivScope (defaultWanted, suppressed, ignoreShouldSuppress) where

import Data.Constraint.Rule (NoDeriv, ignoreDeriv)
import Data.Constraint.Rule.TH (ref)
import Data.Proxy (Proxy (Proxy))
import DerivScopeRules (Source, Target (targetVal), deriveTarget)

-- | Witness for ISSUES.md 2.4: @ignoreDeriv@ puts a local @NoDeriv@ given
-- around its body, but @Deriv@ rules fire in a solver round with no wanteds,
-- which can happen before the body's @NoDeriv@ reaches the givens; the
-- plugin never retracts a derived fact, so the local suppression has no
-- effect today.
--
-- The golden records the intended behavior, and is red until the plugin
-- treats derived facts scope-aware: @defaultWanted@ compiles clean (the
-- imported rule derives by default), and both suppression spellings ---
-- @NoDeriv@ in the signature and @ignoreDeriv@ around the body --- leave
-- the derived constraint unsolved (a deferred @'Target' a@). Today only
-- the signature spelling suppresses; the @ignoreDeriv@ one derives the
-- fact anyway and elaborates clean.
type DeriveTargetRule = $(ref 'deriveTarget)

{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | The imported @Deriv@ rule applies by default.
defaultWanted ∷ ∀ a. Source a ⇒ Proxy a → Int
defaultWanted = targetVal

-- | @NoDeriv@ in the signature suppresses: present from the start of
-- checking, the rule never fires, and the constraint stays unsolved.
suppressed ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Proxy a → Int
suppressed = targetVal

-- | @ignoreDeriv@ should suppress the same way. It currently does not: the
-- body checks clean because the fact was derived before the local
-- @NoDeriv@ became visible.
ignoreShouldSuppress ∷ ∀ a. Source a ⇒ Proxy a → Int
ignoreShouldSuppress p = ignoreDeriv (Proxy @DeriveTargetRule) (targetVal p)
