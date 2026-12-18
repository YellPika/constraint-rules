{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | A module that names the @ordCond@ rule in its import list, so the rule is
-- collected and applied here.
module WithRule (leq) where

import Data.Constraint.Rule.Bool (IsBool, KnownBool (..), ordCond)
import Data.Constraint.Rule.Nat (cmpNat)
import GHC.TypeNats (KnownNat, type (<=?))

leq ∷ ∀ x. KnownNat x ⇒ IsBool (x <=? 5)
leq = isBool
