{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module MinusNoPremise (main) where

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

-- | @minusNat@ needs @3 <= x@ as a given. Asked for without it, its conclusion
-- is used but the premise is reported as unsatisfiable, which the diagnostics
-- record.
natMinusNoPremise ∷ ∀ x → KnownNat x ⇒ Natural
natMinusNoPremise x = natVal (Proxy @(x - 3))

main ∷ IO ()
main = print (natMinusNoPremise 10)
