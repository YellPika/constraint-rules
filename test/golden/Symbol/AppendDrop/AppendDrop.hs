{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module AppendDrop where

import Data.Constraint.Rule (NoIntro, NoSimpl)
import Data.Constraint.Rule.Symbol
import Data.Constraint.Rule.TH (ref)
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import Data.Proxy (Proxy (Proxy))
import GHC.TypeLits (Symbol)
import GHC.TypeNats (KnownNat, Nat)

-- | @takeAppendDrop@ rewrites @Take n s ++ Drop n s@ back to @s@. The rewrite
-- only affects the type, so the case is pinned by the diagnostics rather than
-- printed: a value of the rewritten type would be produced by a class instance
-- rather than by the rule. When the rule fires nothing is reported, and when it
-- does not, the two proxies no longer match and GHC reports a deferred error.
appendDrop₁ ∷ ∀ n → KnownNat n ⇒ Proxy "abcd"
appendDrop₁ n = Proxy @(Take n "abcd" ++ Drop n "abcd")
