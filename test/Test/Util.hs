{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Test.Util where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (..))
import Data.Constraint.Rule.Bool (IsBool (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

data BadProof = BadProof
  deriving (Exception, Show)

badProof ∷ a
badProof = throw BadProof

exc ∷ ∀ a. Exception a ⇒ a → Bool
exc _ = True

trustMe ∷ Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

trustMeHEq ∷ Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

testEq ∷ Dict (Eq a) → a → ()
testEq Dict x = x == x `seq` ()

boolVal ∷ IsBool b → Bool
boolVal IsTrue = True
boolVal IsFalse = False
