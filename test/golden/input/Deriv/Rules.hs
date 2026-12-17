{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Annotated @Deriv@ rules that "Deriv" imports, since an annotated rule is
-- applied automatically only where it is imported.
module Rules where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Deriv))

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

-- | A @Deriv@ rule for @Target@.
{-# ANN deriveTarget Deriv #-}
deriveTarget ∷ ∀ a. Source a ⇒ Dict (Target a)
deriveTarget = sourceTarget @a

-- | A @Deriv@ rule for @Other@.
{-# ANN deriveOther Deriv #-}
deriveOther ∷ ∀ a. Source a ⇒ Dict (Other a)
deriveOther = sourceOther @a
