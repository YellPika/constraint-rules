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
-- module is imported, so every rule it annotates is collected and checked; the
-- cases below exercise those that can be exercised at all.
--
-- Each case is named after the rule it exercises, and @TypeError@ marks a
-- constraint that the rule leaves to GHC. A rewrite that only changes a
-- proxy's type argument is observable only in the diagnostics, since the
-- erased coercion cannot be forced at runtime, so those cases are not printed.
module Symbol (main) where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.GoldenSupport (observe)
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (KnownSymbol, symbolVal)
import GHC.TypeNats (KnownNat, natVal)
import Numeric.Natural (Natural)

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

-- | @drop0@ rewrites @Drop 0 a@ away, which is observable because the rewrite
-- is what makes @KnownSymbol (Drop 0 a)@ solvable by the @KnownSymbol a@ given.
drop₀ ∷ ∀ a. KnownSymbol a ⇒ String
drop₀ = symbolVal (Proxy @(Drop 0 a))

main ∷ IO ()
main = do
  observe "append" (append @"cd")
  observe "take₁" (take₁ @2 @"abcd")
  observe "drop₁" (drop₁ @2 @"abcd")
  observe "drop₀" (drop₀ @"abcd")
  observe "length₁" (length₁ @"abcd")
  observe "take₂" (take₂ @2 @"abcd")
