{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | The same imports as in "WithRule", except that the list for
-- "Data.Constraint.Rule.Bool" names only the classes. @ordCond@ is not among
-- the names in scope, so it is not collected, and the constraint is left for
-- GHC, which cannot solve it.
module WithoutRule (leq) where

import Data.Constraint.Rule.Bool (IsBool, KnownBool (..))
import Data.Constraint.Rule.Nat (cmpNat)
import GHC.TypeNats (KnownNat, type (<=?))

leq ∷ ∀ x. KnownNat x ⇒ IsBool (x <=? 5)
leq = isBool
