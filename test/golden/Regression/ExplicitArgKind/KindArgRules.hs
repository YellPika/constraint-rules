{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnicodeSyntax #-}

module KindArgRules (B (..), C (cVal), cRule) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Intro))
import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))

data B = BB

class C (a ∷ k) where
  cVal ∷ Proxy a → Int

-- | An Intro rule quantified over a kind @k@ and an inhabitant @x ∷ k@. Its
-- variable @x@ has declared kind @k@, which can be instantiated with a kind
-- equal to the supplied argument's kind only through a given equality.
{-# ANN cRule Intro #-}
cRule ∷ ∀ (k ∷ Type) (x ∷ k). Dict (C x)
cRule = error "never evaluated"
