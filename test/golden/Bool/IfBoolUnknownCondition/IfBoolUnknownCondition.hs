{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfBoolUnknownCondition (main) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

-- | @ifBool@ needs @KnownBool b@ to know which branch its equality holds for,
-- so with a variable condition and no singleton in the givens the rewrite does
-- not apply and GHC reports @IsBool (If b m n)@ unsolved at the @isBool@ that
-- needs it. The two branch singletons alone do not say which one to hand back.
ifBoolUnknown ∷ ∀ b m n → (KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolUnknown b m n = isBool

main ∷ IO ()
main = print (ifBoolUnknown True False True)
