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

module DatatypeSimplWanted where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

data Foo a
class C a where
  cVal ∷ Proxy a → Int
instance C Int where cVal _ = 1

r ∷ ∀ a. Dict (Foo a ~ a)
r = unsafeCoerce (Dict ∷ Dict (a ~ a))

probe ∷ Int
probe = withSimpl $(spec 'r) (cVal (Proxy @(Foo Int)) `seq` 0)
