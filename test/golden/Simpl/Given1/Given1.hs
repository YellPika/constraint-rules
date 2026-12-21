{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Given1 (main) where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import qualified Data.Constraint.Rule.TH as TH
import Data.Kind (Type)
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

-- | Bring a fabricated @Eq (Foo a)@ into scope as a given. Its evidence is
-- @Eq a@'s, so a rule has to rewrite the given before the fixture calls any of
-- its methods.
withEq ∷ ∀ a → Eq a ⇒ (Eq (Foo a) ⇒ ()) → ()
withEq a = withDict (coerceDict (Dict @(Eq a)) ∷ Dict (Eq (Foo a)))

-- | A rule that is not requested does not rewrite the given @Eq (Foo a)@.
given₁ ∷ ()
given₁ = withEq Int (testEq Int (go Int))
 where
  go ∷ ∀ a → Eq (Foo a) ⇒ Dict (Eq a)
  go a = Dict

main ∷ IO ()
main = print given₁
