{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Auxiliary module for the @IgnoreDerivScope@ fixture: an annotated
-- @Deriv@ rule the plugin collects automatically, which requires it to be
-- imported --- annotated rules declared in the fixture itself are filtered
-- out of the plugin's rule collection.
module DerivScopeRules (Source (..), Target (..), deriveTarget) where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (RuleUsage (Deriv))
import Data.Proxy (Proxy (Proxy))

class Source a where
  sourceTarget ∷ Proxy a → Dict (Target a)

class Target a where
  targetVal ∷ Proxy a → Int

instance Source Int where
  sourceTarget _ = Dict

instance Target Int where
  targetVal _ = 1

-- | A @Deriv@ rule for @Target@.
{-# ANN deriveTarget Deriv #-}
deriveTarget ∷ ∀ a. Source a ⇒ Dict (Target a)
deriveTarget = sourceTarget (Proxy @a)
