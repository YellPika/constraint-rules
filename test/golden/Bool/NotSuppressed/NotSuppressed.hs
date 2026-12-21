{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module NotSuppressed (main) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

type NotBoolRule = $(ref 'notBool)
{-# ANN type NotBoolRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @notBool@ rule.
notSuppressed ∷ ∀ b → (KnownBool b, NoIntro NotBoolRule) ⇒ IsBool (Not b)
notSuppressed b = isBool

main ∷ IO ()
main = print (notSuppressed True)
