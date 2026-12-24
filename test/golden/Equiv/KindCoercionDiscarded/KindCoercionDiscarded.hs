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
-- @t ∷ H b@; those kind matches succeed only through the given equality. The
-- matcher threads the resulting kind coercions into the instantiation, so the
-- rule applies with well-kinded Core and the fixture compiles cleanly.
witness ∷ ∀ (b ∷ Type) (f ∷ H b → Type) (t ∷ H b). X ~ b ⇒ Proxy (f t) → Int
witness = cVal
