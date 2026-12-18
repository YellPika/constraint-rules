{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IgnoreIntroDefault (main) where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (..), evidence, withDict)
import Data.Constraint.Nat (plusNat)
import Data.Constraint.Rule (NoSimpl, RuleUsage (..), ignoreIntro, ignoreSimpl, withIntro, withSimpl)
import Data.Constraint.Rule.Bool (IsBool, KnownBool (..), ifBool, ifConstraint, isBool)
import Data.Constraint.Rule.Nat (equalNat)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (KnownNat, natVal, type (+))
import Numeric.Natural (Natural)
import Unsafe.Coerce (unsafeCoerce)

data BadProof = BadProof
  deriving Show

instance Exception BadProof

badProof ∷ a
badProof = throw BadProof

trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data A

type family F a

type family G a

type EqualNatRule = $(ref 'equalNat)
{-# ANN type EqualNatRule "HLint: ignore Redundant bracket" #-}

-- | @ignoreIntro@ suppresses that default rule.
ignoreIntroDefault ∷ ∀ x → KnownNat x ⇒ IsBool (x == 5)
ignoreIntroDefault x = ignoreIntro (Proxy @EqualNatRule) isBool

main ∷ IO ()
main = print (ignoreIntroDefault 3)
