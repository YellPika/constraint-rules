{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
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
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module CastKindMismatch where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

data TagA

data Pair1 (x ∷ Bool) (y ∷ Bool)

data Pair2 (x ∷ TagA) (y ∷ TagA)

data PairBool (x ∷ Bool) (y ∷ Bool)

type family Fam (k ∷ Type) ∷ Type where
  Fam (x → y) = x → y

class Box4 (a ∷ Fam k1) (b ∷ k1) (c ∷ k2) where
  boxVal ∷ Proxy a → Proxy b → Proxy c → Int

{-# ANN flipPair Simpl #-}
flipPair ∷ Dict (Pair1 ~~ Pair2)
flipPair = unsafeCoerce (Dict ∷ Dict (() ~ ()))

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

givenBox ∷ Dict (Box4 Pair1 PairBool Pair1)
givenBox = unsafeDict

-- | A kind-changing rewrite under the kind-family cast GHC inserted on the
-- first argument must be rejected by both the predicate rewriter and the
-- coercion builder; only the uncasted third argument is rewritten, yielding
-- one well-kinded target and a matching coercion.
probe ∷ ()
probe =
  withDict givenBox $
    withSimpl
      $(spec 'flipPair)
      (boxVal (Proxy @Pair1) (Proxy @PairBool) (Proxy @Pair2) `seq` ())
