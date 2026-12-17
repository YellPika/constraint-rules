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

-- | The default rules shipped in "Data.Constraint.Rule.Symbol".
--
-- Each case is named after the rule it exercises, and @TypeError@ marks a
-- constraint that the rule leaves to GHC.
module Symbol (main) where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol (
  appendSymbol,
  lengthDrop,
  lengthSymbol,
  lengthTake,
  takeAppendDrop,
  takeSymbol,
 )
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

-- | @lengthSymbol@ solves @KnownNat (Length a)@.
length₁ ∷ ∀ a. KnownSymbol a ⇒ Natural
length₁ = natVal (Proxy @(Length a))

type TakeSymbol = $(ref 'takeSymbol)
{-# ANN type TakeSymbol "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @takeSymbol@ rule.
take₂ ∷ ∀ n a. (KnownNat n, KnownSymbol a, NoIntro TakeSymbol) ⇒ String
take₂ = symbolVal (Proxy @(Take n a))

-- | @takeAppendDrop@ rewrites @Take n s ++ Drop n s@ back to @s@, which is
-- observable only in the type: the rewritten term is the same proxy.
appendDrop₁ ∷ ∀ n. KnownNat n ⇒ Proxy "abcd"
appendDrop₁ = Proxy @(Take n "abcd" ++ Drop n "abcd")

type TakeAppendDrop = $(ref 'takeAppendDrop)
{-# ANN type TakeAppendDrop "HLint: ignore Redundant bracket" #-}

-- | @NoSimpl@ suppresses the default @takeAppendDrop@ rule, so the two proxies
-- no longer match. The rewrite only ever affected the type, so the suppressed
-- case is visible in the diagnostics rather than in the program output.
appendDrop₂ ∷ ∀ n. (KnownNat n, NoSimpl TakeAppendDrop) ⇒ Proxy "abcd"
appendDrop₂ = Proxy @(Take n "abcd" ++ Drop n "abcd")

-- | @lengthTake@ and @lengthDrop@ are annotated with @Intro@ although their
-- goals are type family applications rather than equalities, which canonicalize
-- to a form that the plugin's syntactic matching cannot match yet. Naming the
-- rules here makes the plugin check their annotations; they are not exercised.
type LengthTake = $(ref 'lengthTake)

{-# ANN type LengthTake "HLint: ignore Redundant bracket" #-}

type LengthDrop = $(ref 'lengthDrop)
{-# ANN type LengthDrop "HLint: ignore Redundant bracket" #-}

main ∷ IO ()
main = do
  observe "append" (append @"cd")
  observe "take₁" (take₁ @2 @"abcd")
  observe "length₁" (length₁ @"abcd")
  observe "take₂" (take₂ @2 @"abcd")
  observe "appendDrop₁" (symbolVal (appendDrop₁ @3))
  observe "appendDrop₂" (symbolVal (appendDrop₂ @3))
