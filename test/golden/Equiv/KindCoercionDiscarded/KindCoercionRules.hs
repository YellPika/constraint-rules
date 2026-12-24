{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Auxiliary module for the @KindCoercionDiscarded@ fixture: a rule whose
-- variables have kinds indexed by a type-level constant @X@, so that matching
-- them against a goal whose kinds are indexed by a variable @b@ can only
-- succeed through a given equality @X ~ b@.
module KindCoercionRules (X, H, C (cVal), cRule) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Intro))
import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))

data X
data H (a ∷ Type) = H

class C (a ∷ k) where
  cVal ∷ Proxy a → Int

-- | The kind match for @x@ and @y@ needs the given @X ~ b@; the coercion that
-- witnesses it is what @match@ discards before instantiating the rule.
{-# ANN cRule Intro #-}
cRule ∷ ∀ (x ∷ H X → Type) (y ∷ H X). Dict (C (x y))
cRule = error "never evaluated"
