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

module DropEmpty where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (Symbol)
import GHC.TypeNats (KnownNat, Nat)

-- | @dropEmpty@ rewrites @Drop n ""@ to @""@.
dropEmpty₁ ∷ ∀ (n ∷ Nat) → Proxy ""
dropEmpty₁ (n ∷ Nat) = Proxy @(Drop n "")
