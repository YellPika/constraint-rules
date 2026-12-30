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

module DerivDatatypeEquality where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (withDeriv)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

data Wrap a
class Source a
class Target a where
  tVal ∷ Proxy a → Int
instance Target Int where tVal _ = 1

r ∷ ∀ a. Source a ⇒ Dict (Wrap a ~ a)
r = unsafeCoerce (Dict ∷ Dict (a ~ a))

probe ∷ Source Int ⇒ Int
probe = withDeriv $(spec 'r) (tVal (Proxy @(Wrap Int)) `seq` 0)
