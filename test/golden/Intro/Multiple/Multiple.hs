{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module Multiple (main) where

import Control.Exception (Exception, throw)
import Data.Constraint (Dict (Dict), evidence)
import Data.Constraint.Nat (plusNat, timesNat)
import Data.Constraint.Rule (RuleUsage (Intro), withIntro)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (Proxy))
import GHC.TypeNats (KnownNat, natVal, type (*), type (+))
import Numeric.Natural (Natural)

-- | Evidence that was fabricated on purpose, to check that the evidence a rule
-- produces is really the rule's own.
data BadProof = BadProof
  deriving Show

instance Exception BadProof

-- | A value that throws when evaluated.
badProof ∷ a
badProof = throw BadProof

-- | A rule for the same goal whose evidence is sound, annotated with @Intro@ so
-- that it is applied by default by any module that imports this one.
{-# ANN proof₂ Intro #-}
proof₂ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₂ = evidence (plusNat @m @n)

-- | A rule for @KnownNat (m * n)@ that is not annotated, so it is never
-- applied by default.
proof₃ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m * n))
proof₃ = evidence (timesNat @m @n)

-- | Two explicitly requested rules together solve a constraint that neither
-- solves alone.
multiple ∷ ∀ x y → (KnownNat x, KnownNat y) ⇒ Natural
multiple x y =
  withIntro $(spec 'proof₂)
    $ withIntro $(spec 'proof₃)
    $ natVal (Proxy @(x * y + 5))

main ∷ IO ()
main = print (multiple 10 7)
