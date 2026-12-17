{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

-- | The default rules that "Edge" has its matching checked against. They are
-- declared here so that they are imported, which is the only way an annotated
-- rule is applied automatically.
module Rules where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Intro, Simpl))
import Data.GoldenSupport (badProof, trustMe, unsafeDict)
import GHC.TypeNats (KnownNat, type (+))

data A

type family F a

type family G a

-- | A rule whose pattern is closed: it mentions no type variables.
{-# ANN chainRule Simpl #-}
chainRule ∷ Dict (F A ~ G A)
chainRule = trustMe

-- | A default rule with bad evidence for the goal @KnownNat (m + 5)@.
{-# ANN defaultPlusFive Intro #-}
defaultPlusFive ∷ ∀ m. KnownNat m ⇒ Dict (KnownNat (m + 5))
defaultPlusFive = badProof

-- | A class with no instance, so that a @Marker Int@ given can only come from
-- rewriting a @Marker (F a)@ given.
class Marker a where
  markerValue ∷ Int

markerGiven ∷ Dict (Marker (F a))
markerGiven = unsafeDict
