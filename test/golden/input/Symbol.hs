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

-- | The default rules shipped in "Data.Constraint.Rule.Symbol". The whole
-- module is imported, so every rule it annotates is collected and checked.
-- The cases exercise @appendSymbol@, @takeSymbol@, @dropSymbol@, @take0@,
-- @takeEmpty@, @drop0@, @dropEmpty@, @lengthSymbol@, and @takeAppendDrop@;
-- the remaining rules are collected, so their annotations are checked, but do
-- not fire on the goals noted at the end.
--
-- Each case is named after the rule it exercises, and @TypeError@ marks a
-- constraint that the rule leaves to GHC. A rewrite that only changes a
-- proxy's type argument is observable only in the diagnostics, since the
-- erased coercion cannot be forced at runtime, so those cases are not printed.
module Symbol (main) where

import Control.Exception (SomeException (SomeException), evaluate, try)
import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import Data.Typeable (typeOf)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import GHC.TypeNats (KnownNat, Nat, natVal)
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

-- | @appendSymbol@ solves @KnownSymbol ("ab" ++ a)@.
append ∷ ∀ a. KnownSymbol a ⇒ String
append = symbolVal (Proxy @("ab" ++ a))

-- | @takeSymbol@ solves @KnownSymbol (Take n a)@.
take₁ ∷ ∀ n a. (KnownNat n, KnownSymbol a) ⇒ String
take₁ = symbolVal (Proxy @(Take n a))

-- | @dropSymbol@ solves @KnownSymbol (Drop n a)@.
drop₁ ∷ ∀ n a. (KnownNat n, KnownSymbol a) ⇒ String
drop₁ = symbolVal (Proxy @(Drop n a))

-- | @lengthSymbol@ solves @KnownNat (Length a)@.
length₁ ∷ ∀ a. KnownSymbol a ⇒ Natural
length₁ = natVal (Proxy @(Length a))

type TakeSymbol = $(ref 'takeSymbol)
{-# ANN type TakeSymbol "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @takeSymbol@ rule.
take₂ ∷ ∀ n a. (KnownNat n, KnownSymbol a, NoIntro TakeSymbol) ⇒ String
take₂ = symbolVal (Proxy @(Take n a))

-- | @takeAppendDrop@ rewrites @Take n s ++ Drop n s@ back to @s@. The rewrite
-- only affects the type, so the case is pinned by the diagnostics rather than
-- printed: a value of the rewritten type would be produced by a class instance
-- rather than by the rule. When the rule fires nothing is reported, and when it
-- does not, the two proxies no longer match and GHC reports a deferred error.
appendDrop₁ ∷ ∀ n. KnownNat n ⇒ Proxy "abcd"
appendDrop₁ = Proxy @(Take n "abcd" ++ Drop n "abcd")

type TakeAppendDrop = $(ref 'takeAppendDrop)
{-# ANN type TakeAppendDrop "HLint: ignore Redundant bracket" #-}

-- | @NoSimpl@ suppresses the default @takeAppendDrop@ rule, so the two proxies
-- no longer match. The rewrite only ever affected the type, so the suppressed
-- case is visible in the diagnostics rather than in the program output.
appendDrop₂ ∷ ∀ n. (KnownNat n, NoSimpl TakeAppendDrop) ⇒ Proxy "abcd"
appendDrop₂ = Proxy @(Take n "abcd" ++ Drop n "abcd")

-- | @drop0@ rewrites @Drop 0 a@ away. The goal is stated as the equality
-- directly: @dropSymbol@ would otherwise solve @KnownSymbol (Drop 0 a)@, and a
-- class constraint is not the form @drop0@ is matched against. Only the type
-- changes, so the case is pinned by the diagnostics and not printed.
drop₀ ∷ ∀ (a ∷ Symbol). Proxy a
drop₀ = Proxy @(Drop 0 a)

-- | @takeEmpty@ rewrites @Take n ""@ to @""@. As with @takeAppendDrop@, only
-- the type changes, so the case is pinned by the diagnostics and not printed.
takeEmpty₁ ∷ ∀ (n ∷ Nat). Proxy ""
takeEmpty₁ = Proxy @(Take n "")

-- | @take0@ rewrites @Take 0 a@ to @""@. Only the type changes, so the case
-- is pinned by the diagnostics and not printed.
take₀ ∷ ∀ (a ∷ Symbol). Proxy ""
take₀ = Proxy @(Take 0 a)

-- | @dropEmpty@ rewrites @Drop n ""@ to @""@, likewise pinned by the
-- diagnostics.
dropEmpty₁ ∷ ∀ (n ∷ Nat). Proxy ""
dropEmpty₁ = Proxy @(Drop n "")

-- | The inert rules of "Data.Constraint.Rule.Symbol". Their annotations are
-- checked because the whole module is imported, but none of them fires on a
-- goal the plugin sees: @takeLength@ and @dropLength@ have an arithmetic
-- premise that a deferred goal does not supply, @dropDrop@ and @takeTake@
-- relate two stuck type family applications, and @lengthTake@ and @lengthDrop@
-- are assertions rather than equalities.
main ∷ IO ()
main = do
  observe "append" (append @"cd")
  observe "take₁" (take₁ @2 @"abcd")
  observe "drop₁" (drop₁ @2 @"abcd")
  observe "length₁" (length₁ @"abcd")
  observe "take₂" (take₂ @2 @"abcd")
