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
-- left out, which is what makes it fail: default rules are collected by name
-- scope, so importing only "Data.Constraint.Rule.Nat" brings in @ifNat@ without
-- the @ifConstraint@ rule its rewrite relies on, and not even @KnownBool@ can
-- be named. Importing @Nat@ has to be enough on its own.
natIf ∷ ∀ b m n → (KnownBool b, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf b m n = Dict

main ∷ IO ()
main = print (withDict (natIf True 7 9) (natVal (Proxy @7)))
