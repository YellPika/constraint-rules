{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Uninferrable where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule
import Data.Constraint.Rule.TH (spec)

-- | A rule may not mention type variables that matching cannot infer.
uninferrable ∷ Dict (a ~ b)
uninferrable = undefined

useUninferrable ∷ ()
useUninferrable = withSimpl $(spec 'uninferrable) ()
