{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module IfBoolDefault (main) where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (..), evidence, withDict)
import Data.Constraint.Nat (plusNat)
import Data.Constraint.Rule (NoSimpl, RuleUsage (..), ignoreIntro, ignoreSimpl, withIntro, withSimpl)
import Data.Constraint.Rule.Bool (IsBool, KnownBool (..), ifBool, ifConstraint, isBool)
import Data.Constraint.Rule.Nat (equalNat)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy (Proxy (..))
import Data.Type.Bool (If)
import Data.Type.Equality (type (==))
import GHC.TypeNats (KnownNat, natVal, type (+))
import Numeric.Natural (Natural)
import Unsafe.Coerce (unsafeCoerce)

data BadProof = BadProof
  deriving Show

instance Exception BadProof

badProof ∷ a
badProof = throw BadProof

trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data A

type family F a

type family G a

-- | An imported simplification rule applies by default.
ifBoolDefault ∷ ∀ b m n → (KnownBool b, KnownBool m, KnownBool n) ⇒ IsBool (If b m n)
ifBoolDefault b m n = isBool

main ∷ IO ()
main = print (ifBoolDefault True True False)
