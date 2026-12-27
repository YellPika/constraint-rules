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
import Data.Constraint.Symbol (Drop, Length, Take, type (++))
import qualified Data.Constraint.Symbol as Symbol
import GHC.TypeLits

{-# ANN appendSymbol Intro #-}
appendSymbol ∷ ∀ m n. (KnownSymbol m, KnownSymbol n) ⇒ Dict (KnownSymbol (m ++ n))
appendSymbol = evidence (Symbol.appendSymbol @m)

{-# ANN takeSymbol Intro #-}
takeSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (Take n a))
takeSymbol = evidence Symbol.takeSymbol

{-# ANN dropSymbol Intro #-}
dropSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (Drop n a))
dropSymbol = evidence Symbol.dropSymbol

{-# ANN takeAppendDrop Simpl #-}
takeAppendDrop ∷ ∀ n a. Dict ((Take n a ++ Drop n a) ~ a)
takeAppendDrop = evidence (Symbol.takeAppendDrop @n)

{-# ANN lengthSymbol Intro #-}
lengthSymbol ∷ KnownSymbol a ⇒ Dict (KnownNat (Length a))
lengthSymbol = evidence Symbol.lengthSymbol

{-# ANN takeLength Simpl #-}
takeLength ∷ Length a <= n ⇒ Dict (Take n a ~ a)
takeLength = evidence Symbol.takeLength

{-# ANN take0 Simpl #-}
take0 ∷ Dict (Take 0 a ~ "")
take0 = evidence Symbol.take0

{-# ANN takeEmpty Simpl #-}
takeEmpty ∷ Dict (Take n "" ~ "")
takeEmpty = evidence Symbol.takeEmpty

{-# ANN dropLength Simpl #-}
dropLength ∷ Length a <= n ⇒ Dict (Drop n a ~ "")
dropLength = evidence Symbol.dropLength

{-# ANN drop0 Simpl #-}
drop0 ∷ Dict (Drop 0 a ~ a)
drop0 = evidence Symbol.drop0

{-# ANN dropEmpty Simpl #-}
dropEmpty ∷ Dict (Drop n "" ~ "")
dropEmpty = evidence Symbol.dropEmpty

{-# ANN lengthTake Intro #-}
lengthTake ∷ ∀ n a. Dict (Length (Take n a) <= n)
lengthTake = evidence (Symbol.lengthTake @n @a)

{-# ANN lengthDrop Intro #-}
lengthDrop ∷ ∀ n a. Dict (Length a <= (Length (Drop n a) + n))
lengthDrop = evidence (Symbol.lengthDrop @n @a)

{-# ANN dropDrop Simpl #-}
dropDrop ∷ Dict (Drop n (Drop m a) ~ Drop (n + m) a)
dropDrop = evidence Symbol.dropDrop

{-# ANN takeTake Simpl #-}
takeTake ∷ Dict (Take n (Take m a) ~ Take (Min n m) a)
takeTake = evidence Symbol.takeTake
