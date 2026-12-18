{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module MismatchedArg where

import Data.Constraint.Rule

-- | A requested rule is identified by a name and the arguments it is
-- instantiated at; these have to fit the rule.
mismatchedArg ∷ Use 'Intro ('RuleSpec ('RuleName "Data.Constraint.Rule.Nat" "plusNat") ('RuleArg Int ': '[])) ⇒ ()
mismatchedArg = ()
