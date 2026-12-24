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
-- around its body. Derivation rules introduce facts only for wanted
-- constraints, scoped to those wanteds, so the body's @NoDeriv@ is in the
-- givens before the rule is consulted.
--
-- The golden records the intended behavior: @defaultWanted@ compiles clean
-- (the imported rule derives by default), and both suppression spellings ---
-- @NoDeriv@ in the signature and @ignoreDeriv@ around the body --- leave the
-- derived constraint unsolved (a deferred @'Target' a@).
type DeriveTargetRule = $(ref 'deriveTarget)

{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | The imported @Deriv@ rule applies by default.
defaultWanted ∷ ∀ a. Source a ⇒ Proxy a → Int
defaultWanted = targetVal

-- | @NoDeriv@ in the signature suppresses: present from the start of
-- checking, the rule never fires, and the constraint stays unsolved.
suppressed ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Proxy a → Int
suppressed = targetVal

-- | @ignoreDeriv@ suppresses the same way: the local @NoDeriv@ is visible
-- when the body's wanted @'Target' a@ is checked.
ignoreShouldSuppress ∷ ∀ a. Source a ⇒ Proxy a → Int
ignoreShouldSuppress p = ignoreDeriv (Proxy @DeriveTargetRule) (targetVal p)
