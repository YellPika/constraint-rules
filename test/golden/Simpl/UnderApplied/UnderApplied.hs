{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module UnderApplied where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (gcastWith, (:~:))

-- | A kind-polymorphic constructor, applied to only one of its two arguments in
-- 'givenRewrite', so the rewrite reaches a kind argument whose dependent
-- argument is absent.
data Pair a b

data Wrap a

class EqInt a where
  eqInt ∷ a :~: Int

-- | Marker has no instances, so the rewritten given is the only way to discharge
-- a @Marker@ constraint.
class Marker (f ∷ Type → Type) where
  markerValue ∷ Proxy f → Int

{-# ANN unwrap Simpl #-}
unwrap ∷ ∀ a. EqInt a ⇒ Dict (Wrap a ~ Wrap Int)
unwrap = gcastWith (eqInt @a) Dict

-- | Rewriting @Wrap a@ inside the partially applied @Pair (Wrap a)@ must keep
-- the arguments that are present, so the given @Marker (Pair (Wrap a))@ becomes
-- the wanted @Marker (Pair (Wrap Int))@.
givenRewrite ∷ ∀ a. (EqInt a, Marker (Pair (Wrap a))) ⇒ Int
givenRewrite = withSimpl $(spec 'unwrap) (markerValue (Proxy @(Pair (Wrap Int))))
