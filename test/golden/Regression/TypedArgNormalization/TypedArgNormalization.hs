{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module TypedArgNormalization where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Intro), withIntro)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

class C a where
  cval ∷ Proxy a → Int

type family F a b where
  F Int Int = Bool

r ∷ ∀ a b. Dict (C (F a b))
r = unsafeCoerce (Dict ∷ Dict ())

-- The typed arguments instantiate the Intro rule's goal to C (F Int Int),
-- which reduces to C Bool. That is the wanted constraint below, so the rule
-- should fire and solve it.
use ∷ Int
use = withIntro $(spec 'r [t|Int|] [t|Int|]) (cval (Proxy @Bool))
