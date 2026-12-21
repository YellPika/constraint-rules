{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Drop (main) where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import GHC.TypeNats (KnownNat, Nat, natVal)
import Numeric.Natural (Natural)

-- | @dropSymbol@ solves @KnownSymbol (Drop n a)@.
drop₁ ∷ ∀ n a → (KnownNat n, KnownSymbol a) ⇒ String
drop₁ n a = symbolVal (Proxy @(Drop n a))

main ∷ IO ()
main = print (drop₁ 2 "abcd")
