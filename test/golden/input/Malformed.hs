{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Rules and rule references that are malformed, and the warnings and errors
-- the plugin reports for them.
module Malformed where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (Proxy))

-- | A @Simpl@ rule has to state an equality.
badSimplGoal ∷ Dict (Eq a)
badSimplGoal = undefined

useSimplGoal ∷ ()
useSimplGoal = withSimpl $(spec 'badSimplGoal) ()

-- | A rule may not mention type variables that matching cannot infer.
uninferrable ∷ Dict (a ~ b)
uninferrable = undefined

useUninferrable ∷ ()
useUninferrable = withSimpl $(spec 'uninferrable) ()

-- | A requested rule is identified by a name and the arguments it is
-- instantiated at; these have to fit the rule.
mismatchedArg ∷ Use 'Intro ('RuleSpec ('RuleName "Data.Constraint.Rule.Nat" "plusNat") ('RuleArg Int ': '[])) ⇒ ()
mismatchedArg = ()

-- | Suppressing a rule names the module that declares it.
unknownIgnore ∷ ()
unknownIgnore = ignoreIntro (Proxy @('RuleName "NoSuchModule" "noSuchRule")) ()
