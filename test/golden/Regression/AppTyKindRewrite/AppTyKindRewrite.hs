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

module AppTyKindRewrite where

import AppTyFallbackRules (C, fallback)
import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Intro, Simpl), withIntro, withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

data TagA = A

data G (a ∷ TagA)

{-# ANN flipHead Simpl #-}
flipHead ∷ ∀ (a ∷ Bool → Type). Dict (a ~~ G)
flipHead = unsafeCoerce (Dict ∷ Dict (() ~ ()))

{-# ANN solveG Intro #-}
solveG ∷ ∀ (a ∷ TagA). Dict (C (G a))
solveG = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | @flipHead@ matches the head @f@ of the application @f x@ inside the wanted
-- @C (f x)@ and rewrites it to @G@, whose kind is @TagA → Type@ rather than
-- @Bool → Type@. The argument @x@ still has kind @Bool@, so @G x@ is ill-kinded;
-- the rewrite must be rejected (as for a fixed-kind constructor) or cast @x@
-- along the kind coercion derived from the rule's own @f ~~ G@ equality, not
-- built as an @AppTy@ with a mismatched argument kind.
--
-- In the buggy case the ill-kinded @C (G x)@ wanted is then matched by
-- @solveG@ through the kind coercion derived from the @f ~~ G@ rule equality,
-- producing Core that Core Lint rejects. If @flipHead@ is rejected safely, the
-- default @fallback@ rule rewrites the original wanted to @Solved@ and the
-- fixture compiles cleanly.
probe ∷ ∀ (f ∷ Bool → Type) (x ∷ Bool). Dict (C (f x))
probe = withSimpl $(spec 'flipHead) (withIntro $(spec 'solveG) Dict)
