{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfConstraintFalse (main) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (NoIntro, withIntro)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

-- Phantom evidence targets for the two branches of @If b p q@, each with a
-- method so that the dictionary selected for the branch can be forced.
class P a where
  pVal ∷ Proxy a → Int

class Q a where
  qVal ∷ Proxy a → Int

instance P Int where
  pVal _ = 11

instance Q Int where
  qVal _ = 22

-- | @ifConstraint@ builds the constraint that @If b p q@ selects. The condition
-- has to be a variable: for a literal, GHC reduces @If@ itself and finds the
-- branch's dictionary without the rule.
ifConstraintDefault ∷ ∀ b → (KnownBool b, b ~ 'False ⇒ Q Int, b ~ 'True ⇒ P Int) ⇒ Dict (If b (P Int) (Q Int))
ifConstraintDefault b = Dict

main ∷ IO ()
main = print (case ifConstraintDefault False of Dict → qVal (Proxy @Int))
