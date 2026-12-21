{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module TakeNoIntro (main) where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import GHC.TypeNats (KnownNat, Nat, natVal)
import Numeric.Natural (Natural)

type TakeSymbol = $(ref 'takeSymbol)
{-# ANN type TakeSymbol "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @takeSymbol@ rule.
take₂ ∷ ∀ n a → (KnownNat n, KnownSymbol a, NoIntro TakeSymbol) ⇒ String
take₂ n a = symbolVal (Proxy @(Take n a))

main ∷ IO ()
main = print (take₂ 2 "abcd")
