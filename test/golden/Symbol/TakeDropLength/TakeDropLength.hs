{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module TakeDropLength where

import Data.Constraint.Rule (NoSimpl, withSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref, spec)
import Data.Constraint.Symbol (Drop, Length, Take)
import Data.Proxy (Proxy (..))
import GHC.TypeLits (Nat, Symbol, type (<=))

class Tag (a ∷ Symbol) where
  tagVal ∷ Proxy a → Int

type TakeLengthRule = $(ref 'takeLength)
{-# ANN type TakeLengthRule "HLint: ignore Redundant bracket" #-}

type DropLengthRule = $(ref 'dropLength)
{-# ANN type DropLengthRule "HLint: ignore Redundant bracket" #-}

-- | @takeLength@ applies by default to the canonicalized given
-- @Length a <= n@.
takeDefault ∷ ∀ (n ∷ Nat) (a ∷ Symbol). (Length a <= n, Tag a) ⇒ Proxy (Take n a) → Int
takeDefault = tagVal

-- | @dropLength@ applies by default to the canonicalized given
-- @Length a <= n@.
dropDefault ∷ ∀ (n ∷ Nat) (a ∷ Symbol). (Length a <= n, Tag "") ⇒ Proxy (Drop n a) → Int
dropDefault = tagVal

-- | Explicitly requesting @takeLength@ works even with its default suppressed.
takeExplicit ∷ ∀ (n ∷ Nat) (a ∷ Symbol). (Length a <= n, NoSimpl TakeLengthRule, Tag a) ⇒ Proxy (Take n a) → Int
takeExplicit p = withSimpl $(spec 'takeLength) (tagVal p)

-- | Explicitly requesting @dropLength@ works even with its default suppressed.
dropExplicit ∷ ∀ (n ∷ Nat) (a ∷ Symbol). (Length a <= n, NoSimpl DropLengthRule, Tag "") ⇒ Proxy (Drop n a) → Int
dropExplicit p = withSimpl $(spec 'dropLength) (tagVal p)
