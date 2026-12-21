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

module AppendDropNoSimpl where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (Symbol)
import GHC.TypeNats (KnownNat, Nat)

type TakeAppendDrop = $(ref 'takeAppendDrop)
{-# ANN type TakeAppendDrop "HLint: ignore Redundant bracket" #-}

-- | @NoSimpl@ suppresses the default @takeAppendDrop@ rule, so the two proxies
-- no longer match. The rewrite only ever affected the type, so the suppressed
-- case is visible in the diagnostics rather than in the program output.
appendDrop₂ ∷ ∀ n → (KnownNat n, NoSimpl TakeAppendDrop) ⇒ Proxy "abcd"
appendDrop₂ n = Proxy @(Take n "abcd" ++ Drop n "abcd")
