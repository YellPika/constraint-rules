{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module KindCoercionDiscarded (witness) where

import Data.Kind (Type)
import Data.Proxy (Proxy (Proxy))
import KindCoercionRules

-- | Witness for ISSUES.md 2.2 (the discarded kind coercion): @X ~ b@ relates
-- the indices of the kinds @H X@ and @H b@. The rule's variables
-- @x ∷ H X → Type@ and @y ∷ H X@ are matched against @f ∷ H b → Type@ and
-- @t ∷ H b@; those kind matches succeed only through the given equality, and
-- @match@ discards the coercion that witnesses them. The rule is then
-- instantiated at @f@ and @t@ without transporting along @X ~ b@, producing
-- ill-kinded Core that Core Lint rejects.
--
-- The golden records the expected clean compile (the rule applies with its
-- kind coercion threaded through). Today this fixture fails Core Lint with
-- “Kinds don't match in type application”, once for @x@ and once for @y@.
witness ∷ ∀ (b ∷ Type) (f ∷ H b → Type) (t ∷ H b). X ~ b ⇒ Proxy (f t) → Int
witness = cVal
