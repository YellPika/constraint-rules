{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfNatOnly (main) where

import Data.Constraint (Dict (Dict), withDict)
import Data.Constraint.Rule.Nat
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import GHC.TypeNats (KnownNat, natVal)

-- | The same definition as @Nat/IfKnownBool@, with @Data.Constraint.Rule.Bool@
-- left out, which used not to compile: default rules are collected by name
-- scope, so importing only "Data.Constraint.Rule.Nat" brought @ifNat@ in without
-- the @ifConstraint@ its rewrite relies on, and not even @KnownBool@ could be
-- named. The regression test for importing @Nat@ alone.
natIf ∷ ∀ b m n → (KnownBool b, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf b m n = Dict

main ∷ IO ()
main = print (withDict (natIf True 7 9) (natVal (Proxy @7)))
