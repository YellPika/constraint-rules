{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module KindFamilyCastRewrite where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

type family KindOf (a ∷ Bool) ∷ Type where
  KindOf 'False = Type
  KindOf 'True = Bool → Type

type G ∷ ∀ (a ∷ Bool) → KindOf a
type family G a

class Marker (a ∷ k)

{-# ANN flipB Simpl #-}
flipB ∷ Dict ('False ~ 'True)
flipB = unsafeDict

givenMarker ∷ Dict (Marker (G 'False))
givenMarker = unsafeDict

-- | Rewriting @G 'False@ (of kind @Type@) to @G 'True@ (of kind @Bool → Type@)
-- inside the kind-polymorphic class @Marker@ changes @Marker@'s kind argument.
-- The given should become @Marker (G 'True)@ at kind @Bool → Type@ and discharge
-- the wanted. Instead the kind-family cast GHC inserted around @G 'False@
-- derives a bogus plugin coercion from @KindOf 'True@ to @Type@, so the
-- rewritten given keeps the old @Type@ kind argument and no longer matches the
-- wanted.
probe ∷ Dict (Marker (G 'True))
probe = withDict givenMarker $ withSimpl $(spec 'flipB) Dict
