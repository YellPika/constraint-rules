{-# LANGUAGE ConstraintKinds     #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE KindSignatures      #-}
{-# LANGUAGE RankNTypes          #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE UnicodeSyntax       #-}

module Data.Constraint.Rule.Plugin.Runtime (Cached, cached, unsafeOpenDict) where

import Data.Constraint (Dict (..))
import Data.Kind       (Constraint)
import GHC.TypeNats    (Nat)
import Unsafe.Coerce   (unsafeCoerce)

class Cached (s ∷ Nat)

cached ∷ ∀ (s ∷ Nat). Dict (Cached s)
cached = unsafeCoerce (Dict ∷ Dict (() ~ ()))

{-# INLINE unsafeOpenDict #-}
unsafeOpenDict ∷ ∀ (a ∷ Constraint) (b ∷ Constraint). Dict a → Dict b
unsafeOpenDict d = case d of
  Dict → unsafeCoerce (Dict @a) ∷ Dict b
