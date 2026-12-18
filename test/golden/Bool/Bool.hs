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

import Control.Exception (SomeException (SomeException), evaluate, try)
import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)
import Data.Typeable (typeOf)

-- | Print a label with either the value of an expression or, when evaluating
-- it throws, the type of the exception. Deferred type errors let an unsolved
-- constraint show up as a failure of that one expression rather than a crash.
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

-- | @ifBool@ rewrites @KnownBool (If b m n)@ into
-- @If b (KnownBool m) (KnownBool n)@, which for a known @b@ is one of the two
-- given dictionaries.
ifBoolDefault ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault = isBool

-- | @ordCond@ solves @KnownBool (OrdCond o b c d)@ for a known ordering.
ordCondDefault ∷ ∀ o b c d. (KnownBool b, KnownBool c, KnownBool d, KnownOrdering o) ⇒ IsBool (OrdCond o b c d)
ordCondDefault = isBool

-- Phantom evidence targets for the two branches of @If b p q@, each with a
-- method so that the dictionary selected for the branch can be forced.
class P a where
  pVal ∷ Int

class Q a where
  qVal ∷ Int

instance P Int where
  pVal = 11

instance Q Int where
  qVal = 22

-- | @ifConstraint@ builds the constraint that @If b p q@ selects. The condition
-- has to be a variable: for a literal, GHC reduces @If@ itself and finds the
-- branch's dictionary without the rule.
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
  observe "ifConstraintTrue" (case ifConstraintDefault @'True of Dict → pVal @Int)
  observe "ifConstraintFalse" (case ifConstraintDefault @'False of Dict → qVal @Int)
