{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfFalse (main) where

import Data.Constraint (Dict (Dict), withDict)
import Data.Constraint.Nat (Gcd, Lcm)
import Data.Constraint.Rule (NoIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.Nat
import Data.Constraint.Rule.TH (ref)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (CmpNat, Div, KnownNat, Mod, natVal, type (*), type (+), type (-), type (<=), type (<=?))
import Numeric.Natural (Natural)

-- | @ifNat@ rewrites @KnownNat (If b m n)@ only where @KnownBool b@ says which
-- branch the equality holds for. Without that singleton the rewrite does not
-- apply, so GHC reports @KnownNat (If b m n)@ unsolved at the @Dict@ that needs
-- it. The definition is therefore a deferred type error, and the value below
-- throws.
natIf ∷ ∀ b m n → (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (If b m n))
natIf b m n = Dict

main ∷ IO ()
main = print (withDict (natIf False 7 9) (natVal (Proxy @9)))
