{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | The default rules shipped in "Data.Constraint.Rule.Nat".
--
-- Each case is named after the rule it exercises, and @TypeError@ marks a
-- constraint that the rule leaves to GHC.
module Nat (main) where

import Control.Exception (SomeException (SomeException), evaluate, try)
import Data.Constraint (Dict (Dict), withDict)
import Data.Constraint.Nat (Gcd, Lcm)
import Data.Constraint.Rule (NoIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Constraint.Rule.TH (ref)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import Data.Typeable (typeOf)
import GHC.TypeNats (CmpNat, Div, KnownNat, Mod, natVal, type (*), type (+), type (-), type (<=), type (<=?))
import Numeric.Natural (Natural)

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

-- | @plusNat@ solves @KnownNat (x + 5)@.
natPlus ∷ ∀ x. KnownNat x ⇒ Natural
natPlus = natVal (Proxy @(x + 5))

-- | The default @plusNat@ rule instantiated at two symbolic operands.
natPlus₂ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Natural
natPlus₂ = natVal (Proxy @(m + n))

-- | @timesNat@ solves @KnownNat (x * 5)@.
natTimes ∷ ∀ x. KnownNat x ⇒ Natural
natTimes = natVal (Proxy @(x * 5))

-- | @minusNat@ solves @KnownNat (x - 3)@ when its premise is given.
natMinus ∷ ∀ x. (3 <= x, KnownNat x) ⇒ Natural
natMinus = natVal (Proxy @(x - 3))

-- | @minusNat@ needs @3 <= x@ as a given. Asked for without it, its conclusion
-- is used but the premise is reported as unsatisfiable, which the diagnostics
-- record.
natMinusNoPremise ∷ ∀ x. KnownNat x ⇒ Natural
natMinusNoPremise = natVal (Proxy @(x - 3))

-- | @divNat@ solves @KnownNat (Div x 3)@.
natDiv ∷ ∀ x. KnownNat x ⇒ Natural
natDiv = natVal (Proxy @(Div x 3))

-- | @modNat@ solves @KnownNat (Mod x 3)@.
natMod ∷ ∀ x. KnownNat x ⇒ Natural
natMod = natVal (Proxy @(Mod x 3))

-- | @lcmNat@ solves @KnownNat (Lcm x 6)@.
natLcm ∷ ∀ x. KnownNat x ⇒ Natural
natLcm = natVal (Proxy @(Lcm x 6))

-- | @gcdNat@ solves @KnownNat (Gcd x 6)@.
natGcd ∷ ∀ x. KnownNat x ⇒ Natural
natGcd = natVal (Proxy @(Gcd x 6))

-- | @cmpNat@ solves @KnownOrdering (CmpNat m n)@, observed as a singleton.
natCmp ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ IsOrdering (CmpNat m n)
natCmp = isOrdering

-- | @cmpNat@ and @ordCond@ together solve @KnownBool (x <=? 5)@.
natLeq ∷ ∀ x. KnownNat x ⇒ IsBool (x <=? 5)
natLeq = isBool

-- | @equalNat@ solves @KnownBool (x == 5)@.
natEq ∷ ∀ x. KnownNat x ⇒ IsBool (x == 5)
natEq = isBool

-- | The default @ifNat@ rewrites @KnownNat (If b m n)@ into
-- @If b (KnownNat m) (KnownNat n)@. For a variable @b@ that constraint is not
-- solved from the two @KnownNat@ dictionaries: GHC reports that @KnownBool b@
-- could not be deduced, so the definition is a deferred type error and the
-- value below throws.
natIf ∷ ∀ b m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf = Dict

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @equalNat@ rule.
natEqSuppressed ∷ ∀ x. (KnownNat x, NoIntro EqualNatRule) ⇒ IsBool (x == 5)
natEqSuppressed = isBool

main ∷ IO ()
main = do
  observe "natPlus" (natPlus @10)
  observe "natPlus₂" (natPlus₂ @2 @3)
  observe "natTimes" (natTimes @4)
  observe "natMinus" (natMinus @10)
  observe "natMinusNoPremise" (natMinusNoPremise @10)
  observe "natDiv" (natDiv @10)
  observe "natMod" (natMod @10)
  observe "natLcm" (natLcm @4)
  observe "natGcd" (natGcd @4)
  observe "natCmpLT" (natCmp @3 @5)
  observe "natCmpEQ" (natCmp @5 @5)
  observe "natCmpGT" (natCmp @7 @5)
  observe "natLeqTrue" (natLeq @3)
  observe "natLeqFalse" (natLeq @7)
  observe "natEq" (natEq @5)
  observe "natIfTrue" (withDict (natIf @'True @7 @9) (natVal (Proxy @7)))
  observe "natIfFalse" (withDict (natIf @'False @7 @9) (natVal (Proxy @9)))
  observe "natEqSuppressed" (natEqSuppressed @5)
