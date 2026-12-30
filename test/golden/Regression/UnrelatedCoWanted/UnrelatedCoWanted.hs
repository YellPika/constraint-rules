{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RankNTypes #-}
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

module UnrelatedCoWanted (probe) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

type family Foo a

type family Ugly a ∷ Nat

type family Bar a

type family Baz a ∷ Nat

{-# ANN kindChanging Simpl #-}
kindChanging ∷ ∀ a. Dict (Foo a ~~ Ugly a)
kindChanging = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | The rule matches @Foo Int@, so @Foo Int ~~ Ugly Int@ is solved.
wantFoo ∷ Dict (Foo Int ~~ Ugly Int)
wantFoo = withSimpl $(spec 'kindChanging) Dict

-- | The rule does not match @Bar Int ~~ Baz Int@, so that wanted must remain
-- unsolved and GHC must reject it rather than casting the @Foo@ witness to it.
probe ∷ (Dict (Foo Int ~~ Ugly Int), Dict (Bar Int ~~ Baz Int))
probe = withSimpl $(spec 'kindChanging) (Dict, Dict)
