{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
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
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module SharedKindConflict (probe) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

trust ∷ ∀ a b. Dict (a ~~ b)
trust = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data TagA

data Pair1 (x ∷ Bool) (y ∷ Bool)

data Pair2 (x ∷ TagA) (y ∷ TagA)

data PairBool (x ∷ Bool) (y ∷ Bool)

class Box (a ∷ k) (b ∷ k) where
  boxVal ∷ Proxy a → Proxy b → Int

{-# ANN flipPairs Simpl #-}
flipPairs ∷ Dict (Pair1 ~~ Pair2)
flipPairs = trust

-- | Rewriting @Pair1@ to @Pair2@ in @Box Pair1 PairBool@ would require the
-- shared kind argument to be both @TagA -> TagA -> *@ and
-- @Bool -> Bool -> *@. No well-kinded @Box Pair2 PairBool@ exists, so the
-- rewrite is rejected and the original constraint remains deferred rather than
-- producing ill-kinded Core.
probe ∷ ()
probe = withSimpl $(spec 'flipPairs) (boxVal (Proxy @Pair1) (Proxy @PairBool) `seq` ())
