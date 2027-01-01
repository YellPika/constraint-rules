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

module SimplGivenMultiInstantiation where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))
trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data F a

class Marker a b

{-# ANN unwrap Simpl #-}
unwrap ∷ ∀ a. Dict (F a ~ a)
unwrap = trustMe

-- | A single given class constraint contains two occurrences of the rule
-- pattern @F a@ that match with different substitutions (@a := Int@ and
-- @a := Bool@). Both occurrences should be rewritten, producing @Marker Int
-- Bool@, but each rule application rewrites only one occurrence and the cache
-- blocks the other from firing again.
givenMarker ∷ Dict (Marker (F Int) (F Bool))
givenMarker = unsafeDict

probe ∷ Dict (Marker Int Bool)
probe = withDict givenMarker $ withSimpl $(spec 'unwrap) Dict
