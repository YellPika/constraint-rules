{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Runtime (Cached, cached) where

import Data.Constraint
import GHC.TypeNats
import Unsafe.Coerce

class Cached (s ∷ Nat)

cached ∷ ∀ (s ∷ Nat). Dict (Cached s)
cached = unsafeCoerce (Dict ∷ Dict (() ~ ()))
