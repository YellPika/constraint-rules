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

module GivenRewrite (main) where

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

-- | A class with no instance, so that a @Marker Int@ given can only come from
-- rewriting a @Marker (F a)@ given.
class Marker a where
  markerValue ∷ Proxy a → Int

markerGiven ∷ ∀ a → Dict (Marker (F a))
markerGiven a = unsafeDict

-- | A simplification rule for the goal that @markerGiven@ is stated about.
{-# ANN unwrap Simpl #-}
unwrap ∷ Dict (F a ~ a)
unwrap = trustMe

-- | A simplification rule rewrites a given class constraint in a round in
-- which there are no wanted constraints at all.
givenRewrite ∷ ()
givenRewrite =
  withDict (markerGiven Int) $
    withSimpl $(spec 'unwrap) (markerValue (Proxy @Int) `seq` ())

main ∷ IO ()
main = print givenRewrite
