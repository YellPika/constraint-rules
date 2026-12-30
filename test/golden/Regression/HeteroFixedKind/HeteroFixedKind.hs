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

module HeteroFixedKind where

import Data.Constraint (Dict (..))
import Data.Constraint.Rule (RuleUsage (Simpl), withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

data TagA

data Box (x ∷ Bool)

class C (a ∷ Type)

{-# ANN r Simpl #-}
r ∷ Dict ('True ~~ TagA)
r = unsafeCoerce (Dict ∷ Dict (() ~ ()))

-- | Rewriting @'True@ to @TagA@ would make @Box TagA@ ill-kinded since
-- @Box@'s binder has fixed kind @Bool@. The rewrite must be rejected, leaving
-- the original well-kinded @C (Box 'True)@ unsolved rather than fabricating
-- @C (Box TagA)@.
probe ∷ Dict (C (Box 'True))
probe = withSimpl $(spec 'r) Dict
