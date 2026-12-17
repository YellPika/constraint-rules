-- {-# OPTIONS_GHC -ddump-tc-trace -ddump-to-file       #-}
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
{-# OPTIONS_GHC -Wno-deferred-type-errors #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Test.SimplDefs where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import qualified Data.Constraint.Rule.TH as TH
import Data.Kind (Type)
import Data.Type.Bool (If)
import Data.Type.Equality (type (~~))
import GHC.TypeNats (Nat)
import Test.Util (badProof, testEq, trustMe)
import Unsafe.Coerce (unsafeCoerce)

type family Foo a
type family Bar a

withEq ∷ ∀ a b. Eq a ⇒ (Eq (Foo a) ⇒ b) → b
withEq = withDict (proof₂ @a)

proof₁ ∷ Dict (Foo a ~ a)
proof₁ = badProof

proof₂ ∷ Dict (Foo a ~ a)
proof₂ = trustMe

proof₃ ∷ Dict (Bar a ~ a)
proof₃ = trustMe

proof₄ ∷ Dict (If a (f b) (f c) ~ f (If a b c))
proof₄ = trustMe

wanted₁ ∷ Maybe Int
wanted₁ = Nothing @(Foo Int)

wanted₂ ∷ Maybe Int
wanted₂ = withSimpl $(TH.spec 'proof₁) (Nothing @(Foo Int))

wanted₃ ∷ Maybe Int
wanted₃ = withSimpl $(TH.spec 'proof₂) (Nothing @(Foo Int))

wanted₄ ∷ ()
wanted₄ = testEq @(Foo Int) Dict 0

wanted₅ ∷ ()
wanted₅ = withSimpl $(TH.spec 'proof₁) (testEq @(Foo Int) Dict 0)

wanted₆ ∷ ()
wanted₆ = withSimpl $(TH.spec 'proof₂) (testEq @(Foo Int) Dict 0)

given₁ ∷ ()
given₁ = withEq @Int (testEq @Int go 0)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = Dict

given₂ ∷ ()
given₂ = withEq @Int (testEq @Int go 0)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = withSimpl $(TH.spec 'proof₁) Dict

given₃ ∷ ()
given₃ = withEq @Int (testEq @Int go 0)
 where
  go ∷ Eq (Foo a) ⇒ Dict (Eq a)
  go = withSimpl $(TH.spec 'proof₂) Dict

nested₁ ∷ ()
nested₁ = testEq @Int (Dict @(Eq (Foo (Foo (Foo Int))))) 0

nested₂ ∷ ()
nested₂ =
  withSimpl $(TH.spec 'proof₂) $
    testEq @Int (Dict @(Eq (Foo (Foo (Foo Int))))) 0

multiple₁ ∷ ()
multiple₁ = testEq @(Bar Int) (Dict @(Eq (Foo Int))) 0

multiple₂ ∷ ()
multiple₂ =
  withSimpl $(TH.spec 'proof₂)
    $ withSimpl $(TH.spec 'proof₃)
    $ testEq @(Bar Int) (Dict @(Eq (Foo Int))) 0

kinds ∷ Dict (Eq (If a b c) ~ If a (Eq b) (Eq c))
kinds = withSimpl $(TH.spec 'proof₄) Dict

-- | A kind-polymorphic class, used to exercise given-class rewrites whose
-- arguments would change kinds.
class C (a ∷ k) where
  cInt ∷ Int

instance C Int where
  cInt = 3

type family Ugly a ∷ Nat

trustMeHEq ∷ Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | A heterogeneous rule whose left- and right-hand sides have different
-- kinds: @Foo a ∷ Type@ and @Ugly a ∷ Nat@. The rule’s witness also yields a
-- kind coercion, so rewriting the given @C (Foo a)@ into @C (Ugly a)@ changes
-- @C@’s kind argument from @Type@ to @Nat@.
kindChanging ∷ Dict (Foo a ~~ Ugly a)
kindChanging = trustMeHEq

givenC ∷ Dict (C (Foo a))
givenC = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | The rewritten given is well-kinded at the new kind instantiation, so this
-- definition type checks and can be run.
given₄ ∷ ()
given₄ = withDict (givenC @Int) $
  case goLevel @Int of
    Dict → cInt @Nat @(Ugly Int) `seq` ()
 where
  goLevel ∷ C (Foo a) ⇒ Dict (C (Ugly a))
  goLevel = withSimpl $(TH.spec 'kindChanging) Dict

-- | Homogeneous counterpart: both sides of @Foo a ~~ a@ have the same kind,
-- so the rewrite of the given @C (Foo a)@ into @C a@ keeps @C@’s kind
-- argument unchanged.
proofHEq ∷ Dict (Foo a ~~ a)
proofHEq = trustMeHEq

given₅ ∷ ()
given₅ = withDict (givenC @Int) $
  case goHEq @Int of
    Dict → cInt @Type @Int `seq` ()
 where
  goHEq ∷ C (Foo a) ⇒ Dict (C a)
  goHEq = withSimpl $(TH.spec 'proofHEq) Dict
