{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Symbol (
  appendSymbol,
  takeSymbol,
  dropSymbol,
  takeAppendDrop,
  lengthSymbol,
  takeLength,
  take0,
  takeEmpty,
  dropLength,
  drop0,
  dropEmpty,
  lengthTake,
  lengthDrop,
  dropDrop,
  takeTake,
) where

import Data.Constraint
import Data.Constraint.Nat
import Data.Constraint.Rule
-- The rules below are the plugin-facing wrappers of the same-named lemmas, so
-- keep those lemmas reachable only through the qualified alias.
import qualified Data.Constraint.Symbol as Symbol
import GHC.TypeLits

{-# ANN appendSymbol Intro #-}
appendSymbol ∷ ∀ m n. (KnownSymbol m, KnownSymbol n) ⇒ Dict (KnownSymbol (m Symbol.++ n))
appendSymbol = evidence (Symbol.appendSymbol @m)

{-# ANN takeSymbol Intro #-}
takeSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (Symbol.Take n a))
takeSymbol = evidence Symbol.takeSymbol

{-# ANN dropSymbol Intro #-}
dropSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (Symbol.Drop n a))
dropSymbol = evidence Symbol.dropSymbol

{-# ANN takeAppendDrop Simpl #-}
takeAppendDrop ∷ ∀ n a. Dict ((Symbol.Take n a Symbol.++ Symbol.Drop n a) ~ a)
takeAppendDrop = Symbol.takeAppendDrop @n

{-# ANN lengthSymbol Intro #-}
lengthSymbol ∷ KnownSymbol a ⇒ Dict (KnownNat (Symbol.Length a))
lengthSymbol = evidence Symbol.lengthSymbol

{-# ANN takeLength Simpl #-}
takeLength ∷ Symbol.Length a <= n ⇒ Dict (Symbol.Take n a ~ a)
takeLength = evidence Symbol.takeLength

{-# ANN take0 Simpl #-}
take0 ∷ Dict (Symbol.Take 0 a ~ "")
take0 = Symbol.take0

{-# ANN takeEmpty Simpl #-}
takeEmpty ∷ Dict (Symbol.Take n "" ~ "")
takeEmpty = Symbol.takeEmpty

{-# ANN dropLength Simpl #-}
dropLength ∷ Symbol.Length a <= n ⇒ Dict (Symbol.Drop n a ~ "")
dropLength = evidence Symbol.dropLength

{-# ANN drop0 Simpl #-}
drop0 ∷ Dict (Symbol.Drop 0 a ~ a)
drop0 = Symbol.drop0

{-# ANN dropEmpty Simpl #-}
dropEmpty ∷ Dict (Symbol.Drop n "" ~ "")
dropEmpty = Symbol.dropEmpty

{-# ANN lengthTake Intro #-}
lengthTake ∷ ∀ n a. Dict (Symbol.Length (Symbol.Take n a) <= n)
lengthTake = Symbol.lengthTake @n @a

{-# ANN lengthDrop Intro #-}
lengthDrop ∷ ∀ n a. Dict (Symbol.Length a <= (Symbol.Length (Symbol.Drop n a) + n))
lengthDrop = Symbol.lengthDrop @n @a

{-# ANN dropDrop Simpl #-}
dropDrop ∷ Dict (Symbol.Drop n (Symbol.Drop m a) ~ Symbol.Drop (n + m) a)
dropDrop = Symbol.dropDrop

{-# ANN takeTake Simpl #-}
takeTake ∷ Dict (Symbol.Take n (Symbol.Take m a) ~ Symbol.Take (Min n m) a)
takeTake = Symbol.takeTake
