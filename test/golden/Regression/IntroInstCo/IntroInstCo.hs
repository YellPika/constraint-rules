{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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

module IntroInstCo where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Intro), withIntro)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Unsafe.Coerce (unsafeCoerce)

type family F (a ∷ Type) (b ∷ Type) ∷ Type where
  F Type b = Maybe b
  F a b = Either a b

class C (x ∷ Type)

{-# ANN r Intro #-}
r ∷ ∀ (a ∷ Type) b. Dict (C (F a b))
r = unsafeCoerce (Dict ∷ Dict ())

-- | The typed argument binds @a@ before the goal @C (F a b)@ is normalised to
-- @C (Maybe b)@, and matching then binds @b@. The normalisation coercion must be
-- substituted with the final match substitution so it mentions only @Int@.
probe ∷ Dict (C (Maybe Int))
probe = withIntro $(spec 'r [t|Type|]) Dict
