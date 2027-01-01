{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module DerivHeteroCoWanted where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Deriv), withDeriv)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import GHC.TypeNats (Nat)
import Unsafe.Coerce (unsafeCoerce)

class Source a

type family Foo a

type family Ugly a ∷ Nat

{-# ANN derivRule Deriv #-}
derivRule ∷ ∀ a. Source a ⇒ Dict (Foo a ~~ Ugly a)
derivRule = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | A @Deriv@ rule with a heterogeneous equality goal must introduce its
-- equality as a given for the wanted heterogeneous equality. Bundling the
-- wanted (which carries a solver kind-coercion hole) into the emitted
-- implication instead produces a cyclic coercion let-binding rejected by Core
-- Lint.
probe ∷ Source Int ⇒ Dict (Foo Int ~~ Ugly Int)
probe = withDeriv $(spec 'derivRule) Dict
