{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module KindParamCastMismatch where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Type.Equality (type (~~))
import KindParamCastMismatchRules (C, D, G, Solved, fallback)
import Unsafe.Coerce (unsafeCoerce)

{-# ANN flipG Simpl #-}
flipG ∷ Dict (G 'False ~~ G 'True)
flipG = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | Rewriting @G 'False@ to @G 'True@ inside @C D 'False (G 'False)@ changes
-- @C@'s parameter @b@ from @'False@ to @'True@ along the kind equality
-- @D 'False ~ D 'True@, since @D@ is injective. The plugin rewrites the
-- predicate to @C D 'True (G 'True)@, but cannot extract a coercion for @b@
-- from the application kind @f b@ and falls back to a reflexive coercion. The
-- resulting evidence has the original predicate's type while the wanted is
-- rewritten, so Core Lint rejects the emitted Core. Rejecting the rewrite
-- leaves the original wanted, which @fallback@ solves.
probe ∷ Dict (C D 'False (G 'False))
probe = withSimpl $(spec 'flipG) Dict
