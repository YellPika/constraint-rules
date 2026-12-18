{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | @Deriv@ rules: explicitly requested derivation rules filling wanted
-- constraints, @NoDeriv@ not preventing an explicit request, and a rule
-- annotated in this module not being applied by default.
module Deriv (main) where

import Control.Exception (SomeException (SomeException), evaluate, try)
import Data.Constraint (Dict (..))
import Data.Constraint.Rule (NoDeriv, RuleUsage (Deriv), ignoreDeriv, withDeriv)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (Proxy))
import Data.Typeable (typeOf)

observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ←
    try @SomeException
      ( do
          x ← evaluate action
          evaluate (force (label ++ ": " ++ show x))
      )
  putStrLn $ case r of
    Right line → line
    Left (SomeException e) → label ++ ": " ++ show (typeOf e)
 where
  force ∷ String → String
  force line = length line `seq` line

class Source a where
  sourceTarget ∷ Dict (Target a)
  sourceOther ∷ Dict (Other a)

class Target a where
  targetVal ∷ Int

class Other a where
  otherVal ∷ Int

instance Source Int where
  sourceTarget = Dict
  sourceOther = Dict

instance Target Int where
  targetVal = 1

instance Other Int where
  otherVal = 2

{-# ANN deriveTarget Deriv #-}
deriveTarget ∷ ∀ a. Source a ⇒ Dict (Target a)
deriveTarget = sourceTarget @a

{-# ANN deriveOther Deriv #-}
deriveOther ∷ ∀ a. Source a ⇒ Dict (Other a)
deriveOther = sourceOther @a

type DeriveTargetRule = $(ref 'deriveTarget)
{-# ANN type DeriveTargetRule "HLint: ignore Redundant bracket" #-}

-- | An explicitly requested @Deriv@ rule fills a wanted constraint.
explicitWanted ∷ ∀ a. Source a ⇒ Int
explicitWanted = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | Two explicitly requested @Deriv@ rules fill two wanted constraints.
multipleExplicit ∷ ∀ a. Source a ⇒ (Int, Int)
multipleExplicit =
  withDeriv $(spec 'deriveTarget) $
    withDeriv $(spec 'deriveOther) (targetVal @a, otherVal @a)

-- | An annotated rule in this module is not applied by default: only imported
-- rules are collected.
localDefault ∷ ∀ a. Source a ⇒ Int
localDefault = targetVal @a

-- | An explicitly requested @Deriv@ rule still applies under @NoDeriv@.
explicitUnderNoDeriv ∷ ∀ a. (NoDeriv DeriveTargetRule, Source a) ⇒ Int
explicitUnderNoDeriv = withDeriv $(spec 'deriveTarget) (targetVal @a)

-- | An explicitly requested rule still applies under local @ignoreDeriv@.
explicitUnderIgnoreDeriv ∷ ∀ a. Source a ⇒ Int
explicitUnderIgnoreDeriv =
  ignoreDeriv (Proxy @DeriveTargetRule) $
    withDeriv $(spec 'deriveTarget) (targetVal @a)

main ∷ IO ()
main = do
  observe "explicitWanted" (explicitWanted @Int)
  observe "multipleExplicit" (multipleExplicit @Int)
  observe "localDefault" (localDefault @Int)
  observe "explicitUnderNoDeriv" (explicitUnderNoDeriv @Int)
  observe "explicitUnderIgnoreDeriv" (explicitUnderIgnoreDeriv @Int)
