{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE QuantifiedConstraints #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Exercises the default rules shipped in "Data.Constraint.Rule.Bool".
module Test.BoolDefs where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (NoIntro, withIntro, withSimpl)
import Data.Constraint.Rule.Bool
import Data.Constraint.Rule.TH (ref, spec)
import Data.Type.Bool (If, Not, type (&&), type (||))
import Data.Type.Equality (type (==))
import Data.Type.Ord (OrdCond)

-- | Default @andBool@.
andDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b && c)
andDefault = isBool

-- | Default @orBool@.
orDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b || c)
orDefault = isBool

-- | Default @notBool@.
notDefault ∷ ∀ b. KnownBool b ⇒ IsBool (Not b)
notDefault = isBool

-- | Default @equalBool@.
equalDefault ∷ ∀ b c. (KnownBool b, KnownBool c) ⇒ IsBool (b == c)
equalDefault = isBool

type NotBoolRule = $(ref 'notBool)
{-# ANN type NotBoolRule "HLint: ignore Redundant bracket" #-}

-- | @NoIntro@ suppresses the default @notBool@ rule.
notSuppressed ∷ ∀ b. (KnownBool b, NoIntro NotBoolRule) ⇒ IsBool (Not b)
notSuppressed = isBool

-- | Explicitly requesting a rule still works under @NoIntro@.
notExplicit ∷ ∀ b. (KnownBool b, NoIntro NotBoolRule) ⇒ IsBool (Not b)
notExplicit = withIntro $(spec 'notBool) (isBool @(Not b))

-- Phantom evidence targets for the two branches of @If b p q@.
class P a

class Q a

instance P Int

instance Q Int

-- | Default @ifBool@.
ifBoolDefault ∷ ∀ b m n. (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault = withSimpl $(spec 'ifBool) isBool

-- | Default @ordCond@.
ordCondDefault ∷ ∀ o b c d. (KnownBool b, KnownBool c, KnownBool d, KnownOrdering o) ⇒ IsBool (OrdCond o b c d)
ordCondDefault = isBool

-- | Default @ifConstraint@.
ifConstraintDefault ∷ ∀ b. (KnownBool b, b ~ 'False ⇒ Q Int, b ~ 'True ⇒ P Int) ⇒ Dict (If b (P Int) (Q Int))
ifConstraintDefault = Dict
