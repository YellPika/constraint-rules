{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | @Simpl@ rules: rewriting a wanted constraint, rewriting a given one,
-- rewriting several at once, and rewriting across a change of kind.
--
-- The evidence for the rules here is fabricated, so a rewritten constraint is
-- only ever as sound as @'trustMe'@; @TypeError@ marks a constraint that no
-- rule rewrote.
module Simpl (main) where

import Control.Exception (Exception, SomeException (SomeException), evaluate, throw, try)
import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import qualified Data.Constraint.Rule.TH as TH
import Data.Kind (Type)
import Data.Type.Bool (If)
import Data.Type.Equality (type (~~))
import Data.Typeable (typeOf)
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

data BadProof = BadProof
  deriving Show

instance Exception BadProof

badProof ∷ a
badProof = throw BadProof

trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

trustMeHEq ∷ ∀ a b. Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

coerceDict ∷ ∀ c d. Dict c → Dict d
coerceDict = unsafeCoerce

testEq ∷ ∀ a. Dict (Eq a) → ()
testEq d = withDict d (seq ((==) ∷ a → a → Bool) ())

-- | Print a label with either the value of an expression or, when evaluating
-- it throws, the type of the exception. Deferred type errors let an unsolved
-- constraint show up as a failure of that one expression rather than a crash.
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
  force ∷ String → String
  force line = length line `seq` line

type family Foo a

type family Bar a

-- | Bring a fabricated @Eq (Foo a)@ into scope as a given. Its evidence is
-- @Eq a@'s, so a rule has to rewrite the given before the fixture calls any of
-- its methods.
withEq ∷ ∀ a b. Eq a ⇒ (Eq (Foo a) ⇒ b) → b
withEq = withDict (coerceDict (Dict @(Eq a)) ∷ Dict (Eq (Foo a)))

proof₁ ∷ Dict (Foo a ~ a)
proof₁ = badProof

proof₂ ∷ Dict (Foo a ~ a)
proof₂ = trustMe

proof₃ ∷ Dict (Bar a ~ a)
proof₃ = trustMe

proof₄ ∷ Dict (If a (f b) (f c) ~ f (If a b c))
proof₄ = trustMe

-- | Nothing rewrites the wanted @Maybe Int ~ Maybe (Foo Int)@, so the
-- annotation is a type error.
wanted₁ ∷ Maybe Int
wanted₁ = Nothing @(Foo Int)

-- | A requested rule rewrites the wanted, with evidence that throws.
wanted₂ ∷ Maybe Int
wanted₂ = withSimpl $(TH.spec 'proof₁) (Nothing @(Foo Int))

-- | A requested rule with sound-looking evidence rewrites the wanted.
wanted₃ ∷ Maybe Int
wanted₃ = withSimpl $(TH.spec 'proof₂) (Nothing @(Foo Int))

-- | A wanted class constraint is a type error without a rule.
wanted₄ ∷ ()
wanted₄ = testEq @(Foo Int) Dict

-- | A requested rule rewrites a wanted class constraint, with evidence that
-- throws.
wanted₅ ∷ ()
wanted₅ = withSimpl $(TH.spec 'proof₁) (testEq @(Foo Int) Dict)

-- | A requested rule rewrites a wanted class constraint.
wanted₆ ∷ ()
wanted₆ = withSimpl $(TH.spec 'proof₂) (testEq @(Foo Int) Dict)

-- | A rule that is not requested does not rewrite the given @Eq (Foo a)@.
given₁ ∷ ()
given₁ = withEq @Int (testEq @Int go)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = Dict

-- | A requested rule rewrites a given class constraint, with evidence that
-- throws.
given₂ ∷ ()
given₂ = withEq @Int (testEq @Int go)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = withSimpl $(TH.spec 'proof₁) Dict

-- | A requested rule rewrites a given class constraint.
given₃ ∷ ()
given₃ = withEq @Int (testEq @Int go)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = withSimpl $(TH.spec 'proof₂) Dict

-- | With no rule requested, a constraint buried inside two others is left
-- alone.
nested₁ ∷ ()
nested₁ = testEq @Int (Dict @(Eq (Foo (Foo (Foo Int)))))

-- | One requested rule rewrites a constraint at every layer of a type it is
-- nested in.
nested₂ ∷ ()
nested₂ =
  withSimpl $(TH.spec 'proof₂) $
    testEq @Int (Dict @(Eq (Foo (Foo (Foo Int)))))

-- | With no rule requested, neither of two goals in the same type is rewritten.
multiple₁ ∷ ()
multiple₁ = testEq @(Bar Int) (Dict @(Eq (Foo Int)))

-- | Two requested rules rewrite the two goals, each matching one of them.
multiple₂ ∷ ()
multiple₂ =
  withSimpl $(TH.spec 'proof₂)
    $ withSimpl $(TH.spec 'proof₃)
    $ testEq @(Bar Int) (Dict @(Eq (Foo Int)))

-- | A kind-polymorphic rule matches a goal whose arguments have different
-- kinds: here the condition of @If@ is a 'Bool' while its branches are of the
-- same kind as one another. The equality itself is homogeneous; the
-- heterogeneous case is @kindChanging@ below.
kinds ∷ Dict (Eq (If a b c) ~ If a (Eq b) (Eq c))
kinds = withSimpl $(TH.spec 'proof₄) Dict

-- | The rewritten equality is usable as a given.
kindsSolved ∷ ()
kindsSolved = case kinds of Dict → ()

-- | A kind-polymorphic class, used to exercise given-class rewrites whose
-- arguments would change kinds.
class C (a ∷ k) where
  cInt ∷ Int

instance C Int where
  cInt = 3

type family Ugly a ∷ Nat

-- | A rule whose two sides have different kinds: @Foo a ∷ Type@ and
-- @Ugly a ∷ Nat@. Its witness also yields a kind coercion, so rewriting the
-- given @C (Foo a)@ into @C (Ugly a)@ changes @C@'s kind argument.
kindChanging ∷ Dict (Foo a ~~ Ugly a)
kindChanging = trustMeHEq

givenC ∷ Dict (C (Foo a))
givenC = unsafeDict

-- | The rewritten given is well-kinded at the new kind instantiation, so this
-- definition type checks and can be run.
given₄ ∷ ()
given₄ =
  withDict (givenC @Int) $
    case goLevel @Int of
      Dict → cInt @Nat @(Ugly Int) `seq` ()
 where
  goLevel ∷ C (Foo a) ⇒ Dict (C (Ugly a))
  goLevel = withSimpl $(TH.spec 'kindChanging) Dict

-- | The homogeneous counterpart: both sides of @Foo a ~~ a@ have the same
-- kind, so rewriting the given @C (Foo a)@ into @C a@ leaves @C@'s kind
-- argument unchanged.
proofHEq ∷ Dict (Foo a ~~ a)
proofHEq = trustMeHEq

given₅ ∷ ()
given₅ =
  withDict (givenC @Int) $
    case goHEq @Int of
      Dict → cInt @Type @Int `seq` ()
 where
  goHEq ∷ C (Foo a) ⇒ Dict (C a)
  goHEq = withSimpl $(TH.spec 'proofHEq) Dict

main ∷ IO ()
main = do
  observe "wanted₁" wanted₁
  observe "wanted₂" wanted₂
  observe "wanted₃" wanted₃
  observe "wanted₄" wanted₄
  observe "wanted₅" wanted₅
  observe "wanted₆" wanted₆
  observe "given₁" given₁
  observe "given₂" given₂
  observe "given₃" given₃
  observe "nested₁" nested₁
  observe "nested₂" nested₂
  observe "multiple₁" multiple₁
  observe "multiple₂" multiple₂
  observe "kinds" kindsSolved
  observe "given₄" given₄
  observe "given₅" given₅
