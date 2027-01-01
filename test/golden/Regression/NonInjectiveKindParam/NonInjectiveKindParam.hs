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

module NonInjectiveKindParam where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import NonInjectiveKindParamRules (C, F, Solved, TagA, fallback)
import Unsafe.Coerce (unsafeCoerce)

-- | A heterogeneous equality between @F Bool@ and @F TagA@ says nothing about
-- @Bool ~ TagA@ when the kind family @K@ is open and non-injective. Rewriting
-- @C Bool (F Bool)@ must not change the visible class parameter @k@ from
-- @Bool@ to @TagA@ along a fabricated plugin coercion; it should reject the
-- rewrite and let @fallback@ solve the original wanted.
{-# ANN flipF Simpl #-}
flipF ∷ Dict (F Bool ~~ F TagA)
flipF = unsafeCoerce (Dict ∷ Dict (() ~ ()))

probe ∷ Dict (C Bool (F Bool))
probe = withSimpl $(spec 'flipF) Dict
