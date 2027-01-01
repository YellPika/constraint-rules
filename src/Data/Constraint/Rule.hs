{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule (
  RuleUsage (..),
  RuleArg (..),
  RuleName (..),
  RuleSpec (..),
  Use,
  Ignore,
  Intro,
  Deriv,
  Simpl,
  NoIntro,
  NoDeriv,
  NoSimpl,
  withIntro,
  withDeriv,
  withSimpl,
  ignoreIntro,
  ignoreDeriv,
  ignoreSimpl,
) where

import Data.Constraint.Rule.Plugin.Prelude

import Data.Class.Closed.TH
import Data.Data
import GHC.TypeLits

data RuleUsage = Intro | Deriv | Simpl
  deriving (Data, Eq, Ord, Show)

data RuleArg = ∀ a. RuleArg a
data RuleName = RuleName Symbol Symbol
data RuleSpec = RuleSpec RuleName [RuleArg]

instance Outputable RuleUsage where
  ppr = text . show

close
  [d|
    class Use (ruleUsage ∷ RuleUsage) (ruleSpec ∷ RuleSpec)

    instance Use ruleUsage ruleSpec

    class Ignore (ruleUsage ∷ RuleUsage) (ruleName ∷ RuleName)

    instance Ignore ruleUsage ruleName
    |]

type Wrapper c a r = Proxy a → (c a ⇒ r) → r

type Intro = Use 'Intro
type Deriv = Use 'Deriv
type Simpl = Use 'Simpl
type NoIntro = Ignore 'Intro
type NoDeriv = Ignore 'Deriv
type NoSimpl = Ignore 'Simpl

withIntro ∷ Wrapper Intro a r
withIntro _ = id

withDeriv ∷ Wrapper Deriv a r
withDeriv _ = id

withSimpl ∷ Wrapper Simpl a r
withSimpl _ = id

ignoreIntro ∷ Wrapper NoIntro a r
ignoreIntro _ = id

ignoreDeriv ∷ Wrapper NoDeriv a r
ignoreDeriv _ = id

ignoreSimpl ∷ Wrapper NoSimpl a r
ignoreSimpl _ = id
