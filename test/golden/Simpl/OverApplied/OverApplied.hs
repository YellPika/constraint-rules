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
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module OverApplied where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

type family Pair a ∷ Type → Type

data Wrap a

class Marker a where
  markerValue ∷ Proxy a → Int

-- | A given class constraint containing an over-applied type family.
markerGiven ∷ ∀ a → Dict (Marker (Pair (Wrap a) Bool))
markerGiven a = unsafeDict

{-# ANN unwrap Simpl #-}
unwrap ∷ ∀ a. Dict (Wrap a ~ Int)
unwrap = unsafeCoerce (Dict ∷ Dict (a ~ a))

-- | Rewriting @Wrap Int@ inside @Pair (Wrap Int) Bool@ must keep the trailing
-- @Bool@ so the rule produces the wanted @Marker (Pair Int Bool)@ given.
givenRewrite ∷ ()
givenRewrite =
  withDict (markerGiven Int) $
    withSimpl $(spec 'unwrap) (markerValue (Proxy @(Pair Int Bool)) `seq` ())
