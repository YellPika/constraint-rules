{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Runtime (Cached, cached) where

import Data.Constraint (Dict (..))
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

class Cached (s ∷ Nat)

cached ∷ ∀ (s ∷ Nat). Dict (Cached s)
cached = unsafeCoerce (Dict ∷ Dict (() ~ ()))
