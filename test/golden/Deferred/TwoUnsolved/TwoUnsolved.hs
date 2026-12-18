{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}

module TwoUnsolved where

import Data.Proxy (Proxy (Proxy))
import GHC.TypeNats (KnownNat, Nat, natVal, type (+))
import Numeric.Natural (Natural)

-- | Two unsolved constraints, reported separately.
twoUnsolved ∷ ∀ (x ∷ Nat) (y ∷ Nat) → (KnownNat x, KnownNat y) ⇒ Natural
twoUnsolved x y = natVal (Proxy @(x + 5)) + natVal (Proxy @(y + 7))
