{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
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

module HeteroCastClass where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))
trust ∷ ∀ a b. Dict (a ~~ b)
trust = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data TagA = A

type family Fam (k ∷ Type) ∷ Type where
  Fam Bool = Bool
  Fam TagA = TagA

class Box (a ∷ Fam k) (b ∷ k) where
  boxVal ∷ Proxy a → Proxy b → Int

{-# ANN flipRule Simpl #-}
flipRule ∷ Dict ('True ~~ 'A)
flipRule = trust

-- | A heterogeneous Simpl rule rewriting a given class constraint through the
-- kind-family cast GHC inserts for @Fam k@. Rewriting both @'True@ arguments
-- to @'A@ changes their kinds together with @k@; the target @Box 'A 'A@ is
-- well-kinded, but the cast handler rejects the kind-changing inner rewrite.
givenBox ∷ Dict (Box 'True 'True)
givenBox = unsafeDict

probe ∷ ()
probe =
  withDict givenBox $
    withSimpl $(spec 'flipRule) (boxVal (Proxy @'A) (Proxy @'A) `seq` ())
