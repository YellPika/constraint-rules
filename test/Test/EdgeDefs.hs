{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Exercises edge cases in rule matching and kind-polymorphic
-- simplification rules.
module Test.EdgeDefs where

import Data.Constraint (Dict (..), evidence, withDict)
import qualified Data.Constraint.Nat as Nat
import Data.Constraint.Rule (NoSimpl, RuleUsage (..), ignoreIntro, ignoreSimpl, withIntro, withSimpl)
import Data.Constraint.Rule.Bool (IsBool, isBool)
import Data.Constraint.Rule.Nat (equalNat)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (==))
import GHC.TypeNats (KnownNat, natVal, type (+))
import Numeric.Natural (Natural)
import Test.Util (badProof, trustMe)
import Unsafe.Coerce (unsafeCoerce)

data A

type family F a

type family G a

{-# ANN chainRule Simpl #-}
chainRule ∷ Dict (F A ~ G A)
chainRule = trustMe

-- | Matches the closed rule pattern directly at its own types.
chainForward ∷ Dict (F A ~ G A)
chainForward = withSimpl $(spec 'chainRule) Dict

-- | A simplification rule whose two sides match each other. The plugin applies
-- it twice (as described in the README's termination section) and then stops
-- because the second application is cached; without caching this would loop.
{-# ANN plusCommutes Simpl #-}
plusCommutes ∷ Dict ((m + n) ~ (n + m))
plusCommutes = trustMe

defaultPlusCommutes ∷ ∀ m n. Dict ((m + n) ~ (n + m))
defaultPlusCommutes = withSimpl $(spec 'plusCommutes) Dict

-- | A default rule with bad evidence for the same goal as @goodPlusFive@.
{-# ANN defaultPlusFive Intro #-}
defaultPlusFive ∷ ∀ m. KnownNat m ⇒ Dict (KnownNat (m + 5))
defaultPlusFive = badProof

-- | A good rule for the goal that @defaultPlusFive@ also claims.
goodPlusFive ∷ ∀ m. KnownNat m ⇒ Dict (KnownNat (m + 5))
goodPlusFive = evidence (Nat.plusNat @m @5)

-- | Explicitly requested @Intro@ rules are tried before default ones.
explicitBeatsDefault ∷ ∀ m. KnownNat m ⇒ Natural
explicitBeatsDefault = withIntro $(spec 'goodPlusFive) (natVal (Proxy @(m + 5)))

type ChainRule = $(ref 'chainRule)
{-# ANN type ChainRule "HLint: ignore Redundant bracket" #-}

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | @ignoreSimpl@ suppresses a default simplification rule.
ignoreSimplDefault ∷ (b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
ignoreSimplDefault = ignoreSimpl (Proxy @ChainRule) Dict

-- | @NoSimpl@ suppresses a default simplification rule from a signature.
noSimplSuppressed ∷ (NoSimpl ChainRule, b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
noSimplSuppressed = Dict

-- | @ignoreIntro@ suppresses a default introduction rule.
ignoreIntroDefault ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
ignoreIntroDefault = ignoreIntro (Proxy @EqualNatRule) (isBool @(x == 5))

-- | A class with no instance, so a @Marker Int@ given can only come from
-- rewriting a @Marker (F a)@ given.
class Marker a where
  markerValue ∷ Int

markerGiven ∷ Dict (Marker (F a))
markerGiven = unsafeCoerce (Dict ∷ Dict (() ~ ()))

{-# ANN unwrap Simpl #-}
unwrap ∷ Dict (F a ~ a)
unwrap = trustMe

-- | Rewrites a given class constraint when no wanted constraints are pending.
givenRewrite ∷ ()
givenRewrite =
  withDict (markerGiven @Int) $
    withSimpl $(spec 'unwrap) (markerValue @Int `seq` ())
