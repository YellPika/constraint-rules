{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Given4 (main) where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import qualified Data.Constraint.Rule.TH as TH
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (~~))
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

testEq ∷ ∀ a → Dict (Eq a) → ()
testEq a d = withDict d (seq ((==) ∷ a → a → Bool) ())

type family Foo a

-- | A kind-polymorphic class, used to exercise given-class rewrites whose
-- arguments would change kinds.
class C (a ∷ k) where
  cInt ∷ Proxy a → Int

instance C Int where
  cInt _ = 3

type family Ugly a ∷ Nat

-- | A rule whose two sides have different kinds: @Foo a ∷ Type@ and
-- @Ugly a ∷ Nat@. Its witness also yields a kind coercion, so rewriting the
-- given @C (Foo a)@ into @C (Ugly a)@ changes @C@'s kind argument.
kindChanging ∷ Dict (Foo a ~~ Ugly a)
kindChanging = trustMeHEq

givenC ∷ ∀ a → Dict (C (Foo a))
givenC a = unsafeDict

-- | The rewritten given is well-kinded at the new kind instantiation, so this
-- definition type checks and can be run.
given₄ ∷ ()
given₄ =
  withDict (givenC Int) $
    case goLevel Int of
      Dict → cInt (Proxy @(Ugly Int)) `seq` ()
 where
  goLevel ∷ ∀ a → C (Foo a) ⇒ Dict (C (Ugly a))
  goLevel a = withSimpl $(TH.spec 'kindChanging) Dict

main ∷ IO ()
main = print given₄
