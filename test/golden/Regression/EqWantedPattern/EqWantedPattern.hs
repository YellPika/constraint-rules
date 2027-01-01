{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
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

module EqWantedPattern where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Type.Equality (type (~))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data F (a ∷ Type)
data G (a ∷ Type)

{-# ANN tyConRule Simpl #-}
tyConRule ∷ Dict (F ~ G)
tyConRule = unsafeDict

-- | A Simpl rule whose pattern is a type-constructor head should rewrite the
-- head inside a wanted equality, turning @F Int ~ G Int@ into the reflexive
-- @G Int ~ G Int@. The plugin only rewrites class predicates directly and
-- relies on GHC to use the equality given, which GHC cannot do for @F ~ G@.
probe ∷ Dict (F Int ~ G Int)
probe = withSimpl $(spec 'tyConRule) Dict
