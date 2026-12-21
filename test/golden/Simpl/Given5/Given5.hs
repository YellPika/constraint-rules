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

module Given5 (main) where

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

class C (a ∷ k) where
  cInt ∷ Proxy a → Int

instance C Int where
  cInt _ = 3

givenC ∷ ∀ a → Dict (C (Foo a))
givenC a = unsafeDict

-- | The homogeneous counterpart: both sides of @Foo a ~~ a@ have the same
-- kind, so rewriting the given @C (Foo a)@ into @C a@ leaves @C@'s kind
-- argument unchanged.
proofHEq ∷ Dict (Foo a ~~ a)
proofHEq = trustMeHEq

given₅ ∷ ()
given₅ =
  withDict (givenC Int) $
    case goHEq Int of
      Dict → cInt (Proxy @Int) `seq` ()
 where
  goHEq ∷ ∀ a → C (Foo a) ⇒ Dict (C a)
  goHEq a = withSimpl $(TH.spec 'proofHEq) Dict

main ∷ IO ()
main = print given₅
