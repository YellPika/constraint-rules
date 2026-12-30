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

module HigherSameKindRewrite where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

data F (a ∷ Bool)
data G (a ∷ Bool)
data Higher (f ∷ k → Type)

class C (a ∷ k) where
  cInt ∷ Proxy a → Int

{-# ANN kindChanging Simpl #-}
kindChanging ∷ Dict (F ~ G)
kindChanging = unsafeCoerce (Dict ∷ Dict (() ~ ()))

givenC ∷ Dict (C (Higher F))
givenC = unsafeCoerce (Dict ∷ Dict (() ~ ()))

probe ∷ ()
probe =
  withDict givenC $
    withSimpl
      $(spec 'kindChanging)
      (cInt (Proxy @(Higher G)) `seq` ())
