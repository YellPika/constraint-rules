{-# OPTIONS_GHC -fdefer-type-errors                  #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors            #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}
{-# OPTIONS_GHC -dcore-lint                          #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints  #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE UnicodeSyntax       #-}

module Test.IgnoreDefs where

import Data.Constraint.Rule    (NoIntro)
import Data.Constraint.Rule.TH (ref)
import Data.Proxy              (Proxy (Proxy))
import GHC.TypeNats            (KnownNat, natVal, type (+))
import Numeric.Natural         (Natural)
import Test.IntroDefs          (proof₂)

type Proof₂ = $(ref 'proof₂)
{-# ANN type Proof₂ "HLint: ignore Redundant bracket" #-}

ignored ∷ ∀x. (KnownNat x, NoIntro Proof₂) ⇒ Natural
ignored = natVal (Proxy @(x + 5))
