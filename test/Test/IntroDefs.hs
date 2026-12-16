{-# OPTIONS_GHC -fdefer-type-errors                  #-}
{-# OPTIONS_GHC -Wno-deferred-type-errors            #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}
{-# OPTIONS_GHC -dcore-lint                          #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints  #-}
-- {-# OPTIONS_GHC -ddump-tc-trace -ddump-to-file       #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE FlexibleContexts    #-}
{-# LANGUAGE NoStarIsType        #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell     #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE TypeOperators       #-}
{-# LANGUAGE UnicodeSyntax       #-}

module Test.IntroDefs where

import Data.Constraint         (Dict (..), HasDict (..))
import Data.Constraint.Nat     (plusNat, timesNat)
import Data.Constraint.Rule    (NoIntro, RuleUsage (..), withIntro)
import Data.Constraint.Rule.TH (ref, spec)
import Data.Proxy              (Proxy (Proxy))
import GHC.TypeNats            (KnownNat, natVal, type (*), type (+))
import Numeric.Natural         (Natural)
import Test.Util               (badProof)

proof₁ ∷ (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₁ = badProof

{-# ANN proof₂ Intro #-}
proof₂ ∷ ∀m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₂ = evidence (plusNat @m @n)

proof₃ ∷ ∀m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m * n))
proof₃ = evidence (timesNat @m @n)

test₁ ∷ ∀x. KnownNat x ⇒ Natural
test₁ = natVal (Proxy @(x + 5))

test₂ ∷ ∀x. KnownNat x ⇒ Natural
test₂ = withIntro $(spec 'proof₁) (natVal (Proxy @(x + 5)))

test₃ ∷ ∀x. KnownNat x ⇒ Natural
test₃ = withIntro $(spec 'proof₂) (natVal (Proxy @(x + 5)))

type Proof₂ = $(ref 'proof₂)
{-# ANN type Proof₂ "HLint: ignore Redundant bracket" #-}

test₄ ∷ ∀x. (KnownNat x, NoIntro Proof₂) ⇒ Natural
test₄ = withIntro $(spec 'proof₂) (natVal (Proxy @(x + 5)))

nested₁ ∷ ∀x y. (KnownNat x, KnownNat y) ⇒ Natural
nested₁ = natVal (Proxy @(x + y + 5))

nested₂ ∷ ∀x y. (KnownNat x, KnownNat y) ⇒ Natural
nested₂ = withIntro $(spec 'proof₂) $
  natVal (Proxy @(x + y + 5))

multiple₁ ∷ ∀x y. (KnownNat x, KnownNat y) ⇒ Natural
multiple₁ = withIntro $(spec 'proof₂) $
  natVal (Proxy @(x * y + 5))

multiple₂ ∷ ∀x y. (KnownNat x, KnownNat y) ⇒ Natural
multiple₂ =
  withIntro $(spec 'proof₂) $
  withIntro $(spec 'proof₃) $
    natVal (Proxy @(x * y + 5))
