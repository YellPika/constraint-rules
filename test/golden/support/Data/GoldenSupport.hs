{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | Helpers shared by the golden fixtures.
module Data.GoldenSupport (
  BadProof (..),
  badProof,
  trustMe,
  trustMeHEq,
  unsafeDict,
  coerceDict,
  testEq,
  observe,
) where

import Control.Exception (Exception, SomeException (SomeException), evaluate, throw, try)
import Data.Constraint (Dict (..), withDict)
import Data.Type.Equality (type (~~))
import Data.Typeable (typeOf)
import Unsafe.Coerce (unsafeCoerce)

-- | Evidence that was fabricated on purpose, to check that the evidence a rule
-- produces is really the rule's own.
data BadProof = BadProof
  deriving (Exception, Show)

-- | A value that throws when evaluated.
badProof ∷ a
badProof = throw BadProof

-- | An unchecked nominal equality.
trustMe ∷ Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | An unchecked heterogeneous equality.
trustMeHEq ∷ Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | A dictionary of any constraint, produced without checking. Used to put a
-- given constraint into scope that GHC could never have derived.
unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | Reinterpret the evidence of one constraint as evidence of another. This is
-- memory safe as long as the two constraints have the same representation, so
-- it is used to build evidence whose @'Dict'@ is inspected but whose class
-- methods are only called after a rule has rewritten the constraint.
coerceDict ∷ ∀ c d. Dict c → Dict d
coerceDict = unsafeCoerce

-- | Force the dictionary that a @'Dict (Eq a)@ evidence carries, so that the
-- evidence a rule produced is observable. Nothing else about @a@ is asked for:
-- no value of it is needed, and no other class of it is wanted.
testEq ∷ ∀ a. Dict (Eq a) → ()
testEq d = withDict d (seq ((==) ∷ a → a → Bool) ())

-- | Print a label with either the value of an expression or, when evaluating
-- it throws, the type of the exception. Type errors are deferred, so an
-- unsolved constraint shows up here as a runtime failure of that one
-- expression rather than as a crash of the whole fixture, and a rule whose
-- evidence is @'badProof'@ is told apart from one whose evidence is sound.
observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ←
    try @SomeException
      ( do
          x ← evaluate action
          evaluate (force (label ++ ": " ++ show x))
      )
  putStrLn $ case r of
    Right line → line
    Left (SomeException e) → label ++ ": " ++ show (typeOf e)
 where
  -- Force the whole rendered line inside 'try', so that an exception hidden in
  -- a lazy field of the shown value is reported like one in the value itself.
  force ∷ String → String
  force line = length line `seq` line
