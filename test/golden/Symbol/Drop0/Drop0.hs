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

module Drop0 where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (Symbol)
import GHC.TypeNats (KnownNat, Nat)

-- | @drop0@ rewrites @Drop 0 a@ away. The goal is stated as the equality
-- directly: @dropSymbol@ would otherwise solve @KnownSymbol (Drop 0 a)@, and a
-- class constraint is not the form @drop0@ is matched against.
drop₀ ∷ ∀ (a ∷ Symbol) → Proxy a
drop₀ (a ∷ Symbol) = Proxy @(Drop 0 a)
