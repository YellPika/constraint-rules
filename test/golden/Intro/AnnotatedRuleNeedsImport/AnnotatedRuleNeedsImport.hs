{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE NoStarIsType #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module AnnotatedRuleNeedsImport (main) where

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

-- | An annotated rule is applied automatically only where it is imported, so
-- @proof₂@, declared and annotated in this very module, does not apply here:
-- the constraint is left for GHC, which cannot solve it.
annotatedRuleNeedsImport ∷ ∀ x → KnownNat x ⇒ Natural
annotatedRuleNeedsImport x = natVal (Proxy @(x + 5))

main ∷ IO ()
main = print (annotatedRuleNeedsImport 10)
