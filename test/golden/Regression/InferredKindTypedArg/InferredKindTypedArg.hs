{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module InferredKindTypedArg (probe) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Intro), withIntro)
import Data.Constraint.Rule.TH (spec)
import Unsafe.Coerce (unsafeCoerce)

class C (a ∷ k)

{-# ANN rIntro Intro #-}
rIntro ∷ ∀ a. Dict (C a)
rIntro = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | rIntro's only explicit forall binder is @a@; GHC inserts an inferred
-- @{k}@ before it. The typed argument must instantiate @a := Int@, not the
-- hidden inferred kind variable.
probe ∷ Dict (C Int)
probe = withIntro $(spec 'rIntro [t|Int|]) Dict
