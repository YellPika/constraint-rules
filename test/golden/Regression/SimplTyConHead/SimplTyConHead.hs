{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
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

module SimplTyConHead where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data F a

data G a

class Marker (a ∷ Type) where
  markerValue ∷ Proxy a → Int

{-# ANN tyConRule Simpl #-}
tyConRule ∷ Dict (F ~ G)
tyConRule = unsafeDict

givenMarker ∷ Dict (Marker (F Int))
givenMarker = unsafeDict

-- | The rule's pattern @F@ is the head of the argument application @F Int@ in
-- the given class constraint. With no pending wanteds the plugin should
-- replace that given with @Marker (G Int)@, discharging the wanted
-- @Marker (G Int)@. @rewriteType@ instead intercepts @F Int@ with
-- @splitTyConApp_maybe@ and recurses only over the argument, never rewriting
-- the type-constructor head.
probe ∷ ()
probe =
  withDict givenMarker $
    withSimpl
      $(spec 'tyConRule)
      (markerValue (Proxy @(G Int)) `seq` ())
