{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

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
import Data.Type.Ord (OrdCond)
import GHC.TypeError
import GHC.TypeLits

{-# ANN appendSymbol Intro #-}
appendSymbol ∷ ∀ m n. (KnownSymbol m, KnownSymbol n) ⇒ Dict (KnownSymbol (m Symbol.++ n))
appendSymbol = evidence (Symbol.appendSymbol @m)

{-# ANN takeSymbol Intro #-}
takeSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (n `Symbol.Take` a))
takeSymbol = evidence Symbol.takeSymbol

{-# ANN dropSymbol Intro #-}
dropSymbol ∷ (KnownNat n, KnownSymbol a) ⇒ Dict (KnownSymbol (n `Symbol.Drop` a))
dropSymbol = evidence Symbol.dropSymbol

{-# ANN takeAppendDrop Simpl #-}
takeAppendDrop ∷ ∀ n a. Dict ((n `Symbol.Take` a Symbol.++ n `Symbol.Drop` a) ~ a)
takeAppendDrop = Symbol.takeAppendDrop @n

{-# ANN lengthSymbol Intro #-}
lengthSymbol ∷ KnownSymbol a ⇒ Dict (KnownNat (Symbol.Length a))
lengthSymbol = evidence Symbol.lengthSymbol

-- The premise of each length rule is written in the canonical form GHC's
-- solver produces for @Length a <= n@: @Assert (OrdCond (CmpNat …) …) …@.
-- Rule premises are matched as written, so using the @(<=)@ synonym here would
-- never match the canonicalized given.
type EnoughLength a n =
  Assert
    (OrdCond (Symbol.Length a `CmpNat` n) 'True 'True 'False)
    ( TypeError
        ( 'Text "Cannot satisfy: "
            ':<>: 'ShowType (Symbol.Length a)
            ':<>: 'Text " <= "
            ':<>: 'ShowType n
        )
    )

{-# ANN takeLength Simpl #-}
takeLength
  ∷ EnoughLength a n ⇒ Dict (n `Symbol.Take` a ~ a)
takeLength = evidence Symbol.takeLength

{-# ANN take0 Simpl #-}
take0 ∷ Dict (0 `Symbol.Take` a ~ "")
take0 = Symbol.take0

{-# ANN takeEmpty Simpl #-}
takeEmpty ∷ Dict (n `Symbol.Take` "" ~ "")
takeEmpty = Symbol.takeEmpty

{-# ANN dropLength Simpl #-}
dropLength
  ∷ EnoughLength a n ⇒ Dict (n `Symbol.Drop` a ~ "")
dropLength = evidence Symbol.dropLength

{-# ANN drop0 Simpl #-}
drop0 ∷ Dict (0 `Symbol.Drop` a ~ a)
drop0 = Symbol.drop0

{-# ANN dropEmpty Simpl #-}
dropEmpty ∷ Dict (n `Symbol.Drop` "" ~ "")
dropEmpty = Symbol.dropEmpty

{-# ANN lengthTake Intro #-}
lengthTake ∷ ∀ n a. Dict (Symbol.Length (n `Symbol.Take` a) <= n)
lengthTake = Symbol.lengthTake @n @a

{-# ANN lengthDrop Intro #-}
lengthDrop ∷ ∀ n a. Dict (Symbol.Length a <= (Symbol.Length (n `Symbol.Drop` a) + n))
lengthDrop = Symbol.lengthDrop @n @a

{-# ANN dropDrop Simpl #-}
dropDrop ∷ Dict (n `Symbol.Drop` (m `Symbol.Drop` a) ~ (n + m) `Symbol.Drop` a)
dropDrop = Symbol.dropDrop

{-# ANN takeTake Simpl #-}
takeTake ∷ Dict (n `Symbol.Take` (m `Symbol.Take` a) ~ (n `Min` m) `Symbol.Take` a)
takeTake = Symbol.takeTake
