{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}

module Unsolved where

import Data.Proxy (Proxy (Proxy))
import GHC.TypeNats (KnownNat, Nat, natVal, type (+))
import Numeric.Natural (Natural)

-- | One unsolved constraint.
unsolved ∷ ∀ (x ∷ Nat) → KnownNat x ⇒ Natural
unsolved x = natVal (Proxy @(x + 5))
