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
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module GivenRewriteCast (probe) where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data Pair1 (x ∷ Bool) (y ∷ Bool)
data Pair1b (x ∷ Bool) (y ∷ Bool)
data PairBool (x ∷ Bool) (y ∷ Bool)

type family Fam (k ∷ Type) ∷ Type where
  Fam (x → y) = x → y

class Box (a ∷ Fam k) (b ∷ k) where
  boxVal ∷ Proxy a → Proxy b → Int

{-# ANN flipPairs Simpl #-}
flipPairs ∷ Dict (Pair1 ~ Pair1b)
flipPairs = unsafeDict

-- | GHC wraps the arguments of @Box@ in the kind-family cast inserted by
-- @Fam@. A Simpl rule must rewrite the given class constraint through that cast,
-- replacing @Box Pair1 PairBool@ with @Box Pair1b PairBool@.
givenBox ∷ Dict (Box Pair1 PairBool)
givenBox = unsafeDict

probe ∷ ()
probe =
  withDict givenBox $
    withSimpl
      $(spec 'flipPairs)
      (boxVal (Proxy @Pair1b) (Proxy @PairBool) `seq` ())
