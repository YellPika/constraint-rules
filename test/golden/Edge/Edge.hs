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
-- Rules declared in this module are not default rules, so the matching and
-- loop-guard cases request them explicitly. The suppression cases use rules
-- imported from "Data.Constraint.Rule.Bool" and "Data.Constraint.Rule.Nat",
-- and every suppression has a case showing the rule applies when it is not
-- suppressed.
module Edge (main) where

import Control.Exception (Exception, SomeException (SomeException), evaluate, throw, try)
import Data.Constraint (Dict (..), evidence, withDict)
import Data.Constraint.Nat (plusNat)
import Data.Constraint.Rule (NoSimpl, RuleUsage (..), ignoreIntro, ignoreSimpl, withIntro, withSimpl)
import Data.Constraint.Rule.Bool (IsBool, KnownBool (..), ifBool, ifConstraint, isBool)
import Data.Constraint.Rule.Nat (equalNat)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import Data.Typeable (typeOf)
import GHC.TypeNats (KnownNat, natVal, type (+))
import Numeric.Natural (Natural)
import Unsafe.Coerce (unsafeCoerce)

observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ←
    try @SomeException
      ( do
          x ← evaluate action
          evaluate (force (label ++ ": " ++ show x))
      )
  putStrLn $ case r of
    Right line → line
    Left (SomeException e) → label ++ ": " ++ show (typeOf e)
 where
  force ∷ String → String
  force line = length line `seq` line

data BadProof = BadProof
  deriving Show

instance Exception BadProof

badProof ∷ a
badProof = throw BadProof

trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data A

type family F a

type family G a

{-# ANN chainRule Simpl #-}
chainRule ∷ Dict (F A ~ G A)
chainRule = trustMe

type ChainRule = $(ref 'chainRule)
{-# ANN type ChainRule "HLint: ignore Redundant bracket" #-}

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

type IfBoolRule = $(ref 'ifBool)
{-# ANN type IfBoolRule "HLint: ignore Redundant bracket" #-}

-- | A requested rule applied to a goal exactly its own.
chainForward ∷ Dict (F A ~ G A)
chainForward = withSimpl $(spec 'chainRule) Dict

-- | The same rule applied where the goal only becomes its own after GHC
-- rewrites it with the givens.
chainRewrite ∷ (b ~ A, c ~ b) ⇒ Dict (F c ~ G c)
chainRewrite = withSimpl $(spec 'chainRule) Dict

-- | A simplification rule whose right-hand side matches its own left-hand
-- side. The plugin stops after applying it twice, because it never adds the
-- same constraint twice in one scope; without that this would loop.
{-# ANN plusCommutes Simpl #-}
plusCommutes ∷ Dict ((m + n) ~ (n + m))
plusCommutes = trustMe

plusCommutes₂ ∷ ∀ m n. Dict ((m + n) ~ (n + m))
plusCommutes₂ = withSimpl $(spec 'plusCommutes) Dict

-- | An imported simplification rule applies by default.
ifBoolDefault ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault = isBool

-- | @NoSimpl@ suppresses that default rule.
ifBoolNoSimpl ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n, NoSimpl IfBoolRule) ⇒ IsBool (If b m n)
ifBoolNoSimpl = isBool

-- | @ignoreSimpl@ suppresses it locally.
ifBoolIgnoreSimpl ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolIgnoreSimpl = ignoreSimpl (Proxy @IfBoolRule) (isBool @(If b m n))

-- | A rule for the same goal as the imported @equalNat@, whose evidence throws
-- when forced.
{-# ANN badEqualNat Intro #-}
badEqualNat ∷ ∀ x. KnownNat x ⇒ Dict (KnownBool (x == 5))
badEqualNat = badProof

-- | Explicitly requested rules are tried before default ones, so this uses the
-- bad evidence rather than the imported default rule's sound evidence.
explicitBeatsDefault ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
explicitBeatsDefault = withIntro $(spec 'badEqualNat) (isBool @(x == 5))

-- | The imported introduction rule is applied by default.
defaultIntroUsed ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
defaultIntroUsed = isBool

-- | @ignoreIntro@ suppresses that default rule.
ignoreIntroDefault ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
ignoreIntroDefault = ignoreIntro (Proxy @EqualNatRule) (isBool @(x == 5))

-- | A class with no instance, so that a @Marker Int@ given can only come from
-- rewriting a @Marker (F a)@ given.
class Marker a where
  markerValue ∷ Int

markerGiven ∷ Dict (Marker (F a))
markerGiven = unsafeDict

-- | A simplification rule for the goal that @markerGiven@ is stated about.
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
  observe "plusCommutes₂" (case plusCommutes₂ @2 @3 of Dict → ())
  observe "ifBoolDefault" (ifBoolDefault @'True @'True @'False)
  observe "ifBoolNoSimpl" (ifBoolNoSimpl @'True @'True @'False)
  observe "ifBoolIgnoreSimpl" (ifBoolIgnoreSimpl @'True @'True @'False)
  observe "explicitBeatsDefault" (explicitBeatsDefault @3)
  observe "defaultIntroUsed" (defaultIntroUsed @3)
  observe "ignoreIntroDefault" (ignoreIntroDefault @3)
  observe "givenRewrite" givenRewrite
