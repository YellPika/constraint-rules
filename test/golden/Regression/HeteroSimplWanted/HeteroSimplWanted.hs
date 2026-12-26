{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module HeteroSimplWanted where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

trustMeHEq ∷ ∀ a b. Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

type family Foo a

type family Ugly a ∷ Nat

{-# ANN kindChanging Simpl #-}
kindChanging ∷ ∀ a. Dict (Foo a ~~ Ugly a)
kindChanging = trustMeHEq

-- A Simpl rule whose goal is a heterogeneous equality should solve a wanted
-- constraint of exactly that goal, producing well-typed Core.
wantHetero ∷ Dict (Foo Int ~~ Ugly Int)
wantHetero = withSimpl $(spec 'kindChanging) Dict
