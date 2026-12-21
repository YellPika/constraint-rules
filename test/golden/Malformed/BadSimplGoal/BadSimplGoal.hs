{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module BadSimplGoal where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule
import Data.Constraint.Rule.TH (spec)

-- | A @Simpl@ rule has to state an equality.
badSimplGoal ∷ Dict (Eq a)
badSimplGoal = undefined

useSimplGoal ∷ ()
useSimplGoal = withSimpl $(spec 'badSimplGoal) ()
