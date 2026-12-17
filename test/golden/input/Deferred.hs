{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}

-- | A deferred type error reports each unsolved constraint on its own, which
-- is what lets an @Intro@ rule solve some of a definition's constraints and
-- leave the rest for GHC.
--
-- No plugin is loaded here: this fixture pins the part of GHC's behaviour that
-- the plugin's design depends on.
module Deferred where

import Data.Proxy (Proxy (Proxy))
import GHC.TypeNats (KnownNat, Nat, natVal, type (+))
import Numeric.Natural (Natural)

-- | One unsolved constraint.
unsolved ∷ ∀ (x ∷ Nat). KnownNat x ⇒ Natural
unsolved = natVal (Proxy @(x + 5))

-- | Two unsolved constraints, reported separately.
twoUnsolved ∷ ∀ (x ∷ Nat) (y ∷ Nat). (KnownNat x, KnownNat y) ⇒ Natural
twoUnsolved = natVal (Proxy @(x + 5)) + natVal (Proxy @(y + 7))
