{-# OPTIONS_GHC -fdefer-type-errors                  #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors            #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}
{-# OPTIONS_GHC -dcore-lint                          #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints  #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE UnicodeSyntax       #-}

-- | Exercises the default rules from "Data.Constraint.Rule.Symbol".
--
-- The @lengthTake@ and @lengthDrop@ rules are annotated with @Intro@ since
-- their goals are assertions (type family applications of @(<=)@) rather
-- than equalities, which @Simpl@ rules must be. Assertions canonicalize to
-- forms that the plugin's syntactic matching cannot match yet, so these two
-- rules are referenced here to have the plugin validate their annotations,
-- but not exercised: a malformed annotation makes the plugin emit an
-- @invalid Simpl goal@ warning when compiling this module.
module Test.SymbolDefs where

import           Data.Constraint.Rule        (NoIntro, NoSimpl)
import           Data.Constraint.Rule.Symbol (appendSymbol, lengthDrop, lengthSymbol,
                                              lengthTake, takeAppendDrop, takeSymbol)
import           Data.Constraint.Rule.TH     (ref)
import           Data.Constraint.Symbol      (Drop, Length, Take, type (++))
import           Data.Proxy                  (Proxy (Proxy))
import           GHC.TypeNats                (KnownNat, natVal)
import           GHC.TypeLits                (KnownSymbol, symbolVal)
import           Numeric.Natural             (Natural)

type LengthTake = $(ref 'lengthTake)
{-# ANN type LengthTake "HLint: ignore Redundant bracket" #-}

type LengthDrop = $(ref 'lengthDrop)
{-# ANN type LengthDrop "HLint: ignore Redundant bracket" #-}

append ∷ ∀a. KnownSymbol a ⇒ String
append = symbolVal (Proxy @("ab" ++ a))

take₁ ∷ ∀n a. (KnownNat n, KnownSymbol a) ⇒ String
take₁ = symbolVal (Proxy @(Take n a))

length₁ ∷ ∀a. KnownSymbol a ⇒ Natural
length₁ = natVal (Proxy @(Length a))

type TakeSymbol = $(ref 'takeSymbol)
{-# ANN type TakeSymbol "HLint: ignore Redundant bracket" #-}

take₂ ∷ ∀n a. (KnownNat n, KnownSymbol a, NoIntro TakeSymbol) ⇒ String
take₂ = symbolVal (Proxy @(Take n a))

appendDrop₁ ∷ ∀n. KnownNat n ⇒ Proxy "abcd"
appendDrop₁ = Proxy @(Take n "abcd" ++ Drop n "abcd")

type TakeAppendDrop = $(ref 'takeAppendDrop)
{-# ANN type TakeAppendDrop "HLint: ignore Redundant bracket" #-}

appendDrop₂ ∷ ∀n. (KnownNat n, NoSimpl TakeAppendDrop) ⇒ Proxy "abcd"
appendDrop₂ = Proxy @(Take n "abcd" ++ Drop n "abcd")
