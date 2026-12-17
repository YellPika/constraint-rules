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
import Data.Constraint (Dict (..))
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

-- | Use a @'Dict (Eq a)@ evidence, so that a rule providing it is observable.
testEq ∷ Dict (Eq a) → a → ()
testEq Dict x = x == x `seq` ()

-- | Print a label with either the value of an expression or, when evaluating
-- it throws, the type of the exception. Type errors are deferred, so an
-- unsolved constraint shows up here as a runtime failure of that one
-- expression rather than as a crash of the whole fixture, and a rule whose
-- evidence is @'badProof'@ is told apart from one whose evidence is sound.
observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ← try @SomeException (evaluate action)
  putStrLn
    ( label ++ ": " ++ case r of
        Right x → show x
        Left (SomeException e) → show (typeOf e)
    )
