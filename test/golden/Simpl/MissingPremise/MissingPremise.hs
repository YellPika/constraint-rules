{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module MissingPremise (natIfNoPremise) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Type.Bool (If)
import GHC.TypeNats (KnownNat)

-- | Witness for ISSUES.md 2.5: @ifNat@ matches the wanted
-- @KnownNat (If b m n)@ but its premise @KnownBool b@ is not in the givens,
-- so the rule cannot fire. The golden expects the plugin to say which rule
-- matched and which premise failed alongside GHC's own unsolved-constraint
-- warning. The plugin diagnostic is a warning at the wanted constraint's
-- location, worded:
--
-- > Rule ‘Data.Constraint.Rule.Nat.ifNat’ could not discharge its premises:
-- >     Data.Constraint.Rule.Bool.KnownBool b
--
-- Today only GHC's bare @Could not deduce@ warning is produced, so this
-- fixture is red until the premise diagnostic is implemented.
natIfNoPremise ∷ ∀ b m n → (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIfNoPremise b m n = Dict
