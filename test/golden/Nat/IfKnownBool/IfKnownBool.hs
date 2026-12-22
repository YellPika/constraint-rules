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

module IfKnownBool (main) where

import Data.Constraint (Dict (Dict), withDict)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import GHC.TypeNats (KnownNat, natVal)

-- | A wanted @KnownNat (If b m n)@ with a variable condition is solvable: the
-- @ifNat@ rewrite turns it into @If b (KnownNat m) (KnownNat n)@, and the
-- @ifConstraint@ rule that "Data.Constraint.Rule.Bool" exports discharges that
-- from @KnownBool b@ and the two branch dictionaries. Importing @Bool@ is
-- therefore part of using @ifNat@; @Nat/IfNatOnly@ is the same definition
-- without that import.
natIf ∷ ∀ b m n → (KnownBool b, KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf b m n = Dict

main ∷ IO ()
main = print (withDict (natIf True 7 9) (natVal (Proxy @7)))
