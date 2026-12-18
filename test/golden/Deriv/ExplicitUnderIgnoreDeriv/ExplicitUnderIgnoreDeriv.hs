{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module ExplicitUnderIgnoreDeriv (main) where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (NoDeriv, RuleUsage (Deriv), ignoreDeriv, withDeriv)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (Proxy))

class Source a where
  sourceTarget ∷ Proxy a → Dict (Target a)
  sourceOther ∷ Proxy a → Dict (Other a)

class Target a where
  targetVal ∷ Proxy a → Int

class Other a where
  otherVal ∷ Proxy a → Int

instance Source Int where
  sourceTarget _ = Dict
  sourceOther _ = Dict

instance Target Int where
  targetVal _ = 1

instance Other Int where
  otherVal _ = 2

{-# ANN deriveTarget Deriv #-}
deriveTarget ∷ ∀ a. Source a ⇒ Dict (Target a)
deriveTarget = sourceTarget (Proxy @a)

{-# ANN deriveOther Deriv #-}
deriveOther ∷ ∀ a. Source a ⇒ Dict (Other a)
deriveOther = sourceOther (Proxy @a)

type DeriveTargetRule = $(ref 'deriveTarget)
{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | An explicitly requested rule still applies under local @ignoreDeriv@.
explicitUnderIgnoreDeriv ∷ ∀ a → Source a ⇒ Int
explicitUnderIgnoreDeriv a =
  ignoreDeriv (Proxy @DeriveTargetRule) $
    withDeriv $(spec 'deriveTarget) (targetVal (Proxy @a))

main ∷ IO ()
main = print (explicitUnderIgnoreDeriv Int)
