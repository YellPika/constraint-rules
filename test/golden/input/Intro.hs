{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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

-- | @Intro@ rules: an explicitly requested rule, a rule annotated with @Intro@
-- that is applied only where it is imported, and rules applied one after the
-- other.
--
-- @TypeError@ in the program section marks a constraint the plugin left
-- unsolved, and @BadProof@ a constraint it solved with the fixture's own
-- unsound evidence, so the two are told apart.
module Intro (main) where

import Control.Exception (Exception, SomeException (SomeException), evaluate, throw, try)
import Data.Constraint (Dict (Dict), evidence)
import Data.Constraint.Nat (plusNat, timesNat)
import Data.Constraint.Rule (RuleUsage (Intro), withIntro)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (Proxy))
import Data.Typeable (typeOf)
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

-- | Print a label with either the value of an expression or, when evaluating
-- it throws, the type of the exception. Deferred type errors let an unsolved
-- constraint show up as a failure of that one expression rather than a crash.
observe ∷ ∀ a. Show a ⇒ String → a → IO ()
observe label action = do
  r ←
    try @SomeException
      ( do
          x ← evaluate action
          evaluate (force (label ++ ": " ++ show x))
      )
  putStrLn $ case r of
    Right line → line
    Left (SomeException e) → label ++ ": " ++ show (typeOf e)
 where
  force ∷ String → String
  force line = length line `seq` line

-- | A rule for @KnownNat (m + n)@ whose evidence throws when used.
proof₁ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₁ = badProof

-- | A rule for the same goal whose evidence is sound, annotated with @Intro@ so
-- that it is applied by default by any module that imports this one.
{-# ANN proof₂ Intro #-}
proof₂ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
proof₂ = evidence (plusNat @m @n)

-- | A rule for @KnownNat (m * n)@ that is not annotated, so it is never
-- applied by default.
proof₃ ∷ ∀ m n. (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m * n))
proof₃ = evidence (timesNat @m @n)

-- | An annotated rule is applied automatically only where it is imported, so
-- @proof₂@, declared and annotated in this very module, does not apply here:
-- the constraint is left for GHC, which cannot solve it.
annotatedRuleNeedsImport ∷ ∀ x. KnownNat x ⇒ Natural
annotatedRuleNeedsImport = natVal (Proxy @(x + 5))

-- | An explicitly requested rule whose evidence is not sound.
badEvidence ∷ ∀ x. KnownNat x ⇒ Natural
badEvidence = withIntro $(spec 'proof₁) (natVal (Proxy @(x + 5)))

-- | An explicitly requested rule whose evidence is sound.
explicit ∷ ∀ x. KnownNat x ⇒ Natural
explicit = withIntro $(spec 'proof₂) (natVal (Proxy @(x + 5)))

-- | Two constraints to solve at once, neither of which GHC can solve alone.
nestedUnsolved ∷ ∀ x y. (KnownNat x, KnownNat y) ⇒ Natural
nestedUnsolved = natVal (Proxy @(x + y + 5))

-- | A requested rule is applied again to the constraint its own rewrite
-- exposes, so both @x + y@ and @(x + y) + 5@ are solved.
nested ∷ ∀ x y. (KnownNat x, KnownNat y) ⇒ Natural
nested = withIntro $(spec 'proof₂) (natVal (Proxy @(x + y + 5)))

-- | One rule does not reach through the other's goal.
multipleUnsolved ∷ ∀ x y. (KnownNat x, KnownNat y) ⇒ Natural
multipleUnsolved = withIntro $(spec 'proof₂) (natVal (Proxy @(x * y + 5)))

-- | Two explicitly requested rules together solve a constraint that neither
-- solves alone.
multiple ∷ ∀ x y. (KnownNat x, KnownNat y) ⇒ Natural
multiple =
  withIntro $(spec 'proof₂)
    $ withIntro $(spec 'proof₃)
    $ natVal (Proxy @(x * y + 5))

main ∷ IO ()
main = do
  observe "annotatedRuleNeedsImport" (annotatedRuleNeedsImport @10)
  observe "badEvidence" (badEvidence @10)
  observe "explicit" (explicit @10)
  observe "nestedUnsolved" (nestedUnsolved @10 @7)
  observe "nested" (nested @10 @7)
  observe "multipleUnsolved" (multipleUnsolved @10 @7)
  observe "multiple" (multiple @10 @7)
