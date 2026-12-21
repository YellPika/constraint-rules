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

module BadEvidence (main) where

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

-- | A rule for @KnownNat (m + n)@ whose evidence throws when used.
proof₁ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₁ = badProof

-- | An explicitly requested rule whose evidence is not sound.
badEvidence ∷ ∀ x → KnownNat x ⇒ Natural
badEvidence x = withIntro $(spec 'proof₁) (natVal (Proxy @(x + 5)))

main ∷ IO ()
main = print (badEvidence 10)
