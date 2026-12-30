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

module MultiKindGivenRewrite where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

data B
data FBool (b ∷ Bool) (c ∷ Bool)
data FB (b ∷ B) (c ∷ B)
data Higher (f ∷ k1 → k2 → Type)

class C (a ∷ k) where
  cInt ∷ Proxy a → Int

{-# ANN kindChanging Simpl #-}
kindChanging ∷ Dict (FBool ~~ FB)
kindChanging = unsafeCoerce (Dict ∷ Dict (() ~ ()))

givenC ∷ Dict (C (Higher FBool))
givenC = unsafeCoerce (Dict ∷ Dict (() ~ ()))

probe ∷ ()
probe =
  withDict givenC $
    withSimpl
      $(spec 'kindChanging)
      (cInt (Proxy @(Higher FB)) `seq` ())
