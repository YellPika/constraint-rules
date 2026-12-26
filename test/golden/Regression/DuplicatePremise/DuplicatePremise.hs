{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module DuplicatePremise where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (withDeriv)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (Proxy))

class C a
class D a where
  dVal ∷ Proxy a → Int

-- | A Deriv rule whose two premises are the same constraint.
derivDup ∷ ∀ a. (C a, C a) ⇒ Dict (D a)
derivDup = error "never evaluated"

-- | A single given @C a@ satisfies both premises: the same dictionary can be
-- passed to both arguments of @derivDup@. The plugin's @matchAny@ consumes a
-- distinct given per premise, so it cannot fire and @D a@ remains unsolved.
use ∷ ∀ a. C a ⇒ Proxy a → Int
use = withDeriv $(spec 'derivDup) dVal
