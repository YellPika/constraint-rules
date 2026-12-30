{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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

module CoWantedWrongEquality (probe) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

trustMeHEq ∷ ∀ a b. Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

type family Foo a
type family Ugly a ∷ Nat
type family Bar a ∷ Nat

{-# ANN ruleFooUgly Simpl #-}
ruleFooUgly ∷ ∀ a. Dict (Foo a ~~ Ugly a)
ruleFooUgly = trustMeHEq

-- | The rule proves @Foo a ~~ Ugly a@, not @Foo a ~~ Bar a@. Matching @Foo a@
-- against a subterm of the wanted @Foo Int ~~ Bar Int@ must not make the rule's
-- witness discharge that wanted.
probe ∷ Dict (Foo Int ~~ Bar Int)
probe = withSimpl $(spec 'ruleFooUgly) Dict
