{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | Which import brings a rule into scope. An annotated rule is applied
-- automatically only where its name is imported, so an explicit import list
-- that leaves the rule's name out leaves the rule out too. The two helper
-- modules differ only in their import lists, which is why each of them loads
-- the plugin itself: a rule is collected per module that uses it.
module Imports (main) where

import Data.GoldenSupport (observe)
import qualified WithRule
import qualified WithoutRule

main ∷ IO ()
main = do
  observe "withRule" (WithRule.leq @3)
  observe "withoutRule" (WithoutRule.leq @3)
