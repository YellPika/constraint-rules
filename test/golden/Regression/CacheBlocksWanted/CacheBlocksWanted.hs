{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module CacheBlocksWanted where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))
trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data F a

class Marker a
class Other a where
  otherValue ∷ Proxy a → Int
instance Other Int where otherValue _ = 7

{-# ANN unwrap Simpl #-}
unwrap ∷ ∀ a. Dict (F a ~ a)
unwrap = trustMe

givenMarker ∷ Dict (Marker (F Int))
givenMarker = unsafeDict

-- | Rewriting a given class constraint with @unwrap@ records the rule goal
-- @F Int ~ Int@ in the cache. The wanted @Other (F Int)@ needs the same rule
-- instantiation and should be rewritten to @Other Int@, but the cache guard
-- suppresses the rule, leaving the wanted unsolved.
probe ∷ Int
probe =
  withDict givenMarker $
    withSimpl $(spec 'unwrap) (otherValue (Proxy @(F Int)))
