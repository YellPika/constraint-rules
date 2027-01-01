{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module ClassHeadArityRewrite where

import ClassHeadArityRules (C, fallback)
import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

class D (a ∷ Type) (b ∷ Type)

{-# ANN flipCD Simpl #-}
flipCD ∷ Dict (C ~~ D)
flipCD = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | Rewriting the class head @C@ of the wanted @C Int@ to @D@ yields the
-- partially applied @D Int@, whose kind is @Type → Constraint@ rather than
-- @Constraint@. The rewrite must be rejected, leaving @fallback@ to solve the
-- original wanted; instead the prefix fold accepts @D Int@ without checking
-- the rewritten result kind and @rewriteClassWanted@ passes it on as a wanted
-- predicate, causing GHC to panic in @typeOrConstraint@.
probe ∷ Dict (C Int)
probe = withSimpl $(spec 'flipCD) Dict
