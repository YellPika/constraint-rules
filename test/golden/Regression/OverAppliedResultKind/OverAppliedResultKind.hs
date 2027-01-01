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

module OverAppliedResultKind where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import OverAppliedResultKindRules (F, Marker, fallback)
import Unsafe.Coerce (unsafeCoerce)

data TagA = A

{-# ANN flipR Simpl #-}
flipR ∷ Dict ('True ~~ 'A)
flipR = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | @F 'True@ has kind @Bool → Type@, so the application @F 'True 'False@ is
-- well-kinded. Rewriting @'True@ to @'A@ changes @F@'s kind to
-- @TagA → Type@, leaving the trailing @'False@ argument (kind @Bool@)
-- ill-kinded. The rewrite must be rejected, leaving @fallback@ to solve the
-- original wanted; instead @fixWith@ validates only the arguments covered by
-- @tyConTyVars@ and emits @Marker (F 'A 'False)@, which Core Lint rejects with
-- a kind application error.
probe ∷ Dict (Marker (F 'True 'False))
probe = withSimpl $(spec 'flipR) Dict
