{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | A default rule that cannot be used: its goal is not an equality, although
-- it is annotated as a @Simpl@ rule.
module BadDefaultRule where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Simpl))

{-# ANN badRule Simpl #-}
badRule ∷ Dict (Eq a)
badRule = undefined
