{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Rule matching and suppression.
--
-- Every suppression here has a case right above it showing that the rule
-- applies when it is not suppressed. Two sources of default rules are
-- involved: the ones declared in "Rules" and the ones imported from
-- "Data.Constraint.Rule.Nat", since an annotated rule is applied automatically
-- only where its name is imported.
module Edge (main) where

import Data.Constraint (Dict (..), evidence, withDict)
import Data.Constraint.Nat (plusNat)
import Data.Constraint.Rule (NoSimpl, RuleUsage (..), ignoreIntro, ignoreSimpl, withIntro, withSimpl)
import Data.Constraint.Rule.Bool (IsBool, isBool)
import Data.Constraint.Rule.Nat (equalNat)
import Data.Constraint.Rule.TH (ref, spec)
import Data.GoldenSupport (observe, trustMe)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (==))
import GHC.TypeNats (KnownNat, natVal, type (+))
import Numeric.Natural (Natural)
import Rules

type ChainRule = $(ref 'chainRule)
{-# ANN type ChainRule "HLint: ignore Redundant bracket" #-}

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | A rule that is applied to a goal exactly its own.
chainForward ∷ Dict (F A ~ G A)
chainForward = withSimpl $(spec 'chainRule) Dict

-- | The same default rule, applied where the goal only becomes its own after
-- GHC rewrites it with the givens.
chainRewrite ∷ (b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
chainRewrite = Dict

-- | @NoSimpl@ suppresses that rule, stated in a signature.
chainNoSimpl ∷ (NoSimpl ChainRule, b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
chainNoSimpl = Dict

-- | @ignoreSimpl@ suppresses that rule, stated locally.
chainIgnoreSimpl ∷ (b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
chainIgnoreSimpl = ignoreSimpl (Proxy @ChainRule) Dict

-- | A simplification rule whose right-hand side matches its own left-hand
-- side. The plugin stops after applying it twice, because it never adds the
-- same constraint twice in one scope; without that this would loop.
{-# ANN plusCommutes Simpl #-}
plusCommutes ∷ Dict ((m + n) ~ (n + m))
plusCommutes = trustMe

plusCommutes₂ ∷ ∀ m n. Dict ((m + n) ~ (n + m))
plusCommutes₂ = withSimpl $(spec 'plusCommutes) Dict

-- | A rule for the same goal as the imported @defaultPlusFive@, whose evidence
-- is sound.
goodPlusFive ∷ ∀ m. KnownNat m ⇒ Dict (KnownNat (m + 5))
goodPlusFive = evidence (plusNat @m @5)

-- | Explicitly requested rules are tried before default ones, so this uses the
-- sound evidence rather than the default rule's.
explicitBeatsDefault ∷ ∀ m. KnownNat m ⇒ Natural
explicitBeatsDefault = withIntro $(spec 'goodPlusFive) (natVal (Proxy @(m + 5)))

-- | The default rule for the same goal has bad evidence.
defaultIsUsed ∷ ∀ m. KnownNat m ⇒ Natural
defaultIsUsed = natVal (Proxy @(m + 5))

-- | An introduction rule imported from "Data.Constraint.Rule.Nat" is applied by
-- default.
defaultIntroUsed ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
defaultIntroUsed = isBool

-- | @ignoreIntro@ suppresses that same default rule.
ignoreIntroDefault ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
ignoreIntroDefault = ignoreIntro (Proxy @EqualNatRule) (isBool @(x == 5))

-- | A rule for the goal that @markerGiven@ is stated about.
{-# ANN unwrap Simpl #-}
unwrap ∷ Dict (F a ~ a)
unwrap = trustMe

-- | A simplification rule rewrites a given class constraint in a round in
-- which there are no wanted constraints at all.
givenRewrite ∷ ()
givenRewrite =
  withDict (markerGiven @Int) $
    withSimpl $(spec 'unwrap) (markerValue @Int `seq` ())

main ∷ IO ()
main = do
  observe "chainForward" (case chainForward of Dict → ())
  observe "chainRewrite" (case chainRewrite @A @A of Dict → ())
  observe "chainNoSimpl" (case chainNoSimpl @A @A of Dict → ())
  observe "chainIgnoreSimpl" (case chainIgnoreSimpl @A @A of Dict → ())
  observe "plusCommutes₂" (case plusCommutes₂ @2 @3 of Dict → ())
  observe "defaultIsUsed" (defaultIsUsed @5)
  observe "explicitBeatsDefault" (explicitBeatsDefault @5)
  observe "defaultIntroUsed" (defaultIntroUsed @3)
  observe "ignoreIntroDefault" (ignoreIntroDefault @3)
  observe "givenRewrite" givenRewrite
