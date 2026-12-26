{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDecls #-}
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
{-# OPTIONS_GHC -fdefer-type-errors #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module HigherKindGivenRewrite (main) where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Type.Equality (type (~~))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

trustMeHEq ∷ ∀ a b. Dict (a ~~ b)
trustMeHEq = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data B
data FB (b ∷ B)
data FBool (b ∷ Bool)
data Higher (f ∷ k → Type)

class C (a ∷ k) where
  cInt ∷ Proxy a → Int

instance C Int where
  cInt _ = 3

-- | A heterogeneous equality between type constructors whose kinds differ.
-- Rewriting @FBool@ by @FB@ inside @Higher@ changes both @Higher@'s kind
-- argument (@Bool@ becomes @B@) and the kind of its higher-kinded argument.
kindChanging ∷ Dict (FBool ~~ FB)
kindChanging = trustMeHEq

givenC ∷ Dict (C (Higher FBool))
givenC = unsafeDict

-- | With no pending wanteds, the Simpl rule rewrites the given class
-- constraint. @fixKinds@ only recognises a kind argument's dependency when a
-- later binder's kind is exactly that kind variable; @f :: k → Type@ is not,
-- so @Higher@'s kind argument stays @Bool@ while @FB@ has kind @B → Type@.
-- The fabricated given is ill-kinded and no longer matches the wanted
-- @C (Higher FB)@.
probe ∷ ()
probe =
  withDict givenC $
    withSimpl $(spec 'kindChanging) (cInt (Proxy @(Higher FB)) `seq` ())

main ∷ IO ()
main = print probe
