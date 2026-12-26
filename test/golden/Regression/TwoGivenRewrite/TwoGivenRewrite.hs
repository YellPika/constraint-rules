{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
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

module TwoGivenRewrite (main) where

import Data.Constraint (Dict (..), withDict)
import Data.Constraint.Rule (withSimpl)
import Data.Constraint.Rule.TH (spec)
import Data.Proxy (Proxy (..))
import Unsafe.Coerce (unsafeCoerce)

unsafeDict ∷ ∀ c. Dict c
unsafeDict = unsafeCoerce (Dict ∷ Dict (() ~ ()))

trustMe ∷ ∀ a b. Dict (a ~ b)
trustMe = unsafeCoerce (Dict ∷ Dict (() ~ ()))

data A
type family F a

class C a where
  cVal ∷ Proxy a → Int
class D a where
  dVal ∷ Proxy a → Int

givenC ∷ Dict (C (F A))
givenC = unsafeDict

givenD ∷ Dict (D (F A))
givenD = unsafeDict

unwrap ∷ Dict (F a ~ a)
unwrap = trustMe

-- | Both given class constraints contain the rule's pattern @F A@, so with no
-- pending wanteds both should be replaced by @C A@ and @D A@ respectively.
-- The plugin records the rule's equality goal @F A ~ A@ in its cache and
-- checks that record before the given-replacement branch too, so after
-- rewriting @C (F A)@ it refuses to rewrite @D (F A)@ with the same equality:
-- the record is of the equality added, not of the distinct constraint @D A@.
probe ∷ ()
probe =
  withDict givenC
    $ withDict givenD
    $ withSimpl
      $(spec 'unwrap)
      (cVal (Proxy @A) `seq` dVal (Proxy @A) `seq` ())

main ∷ IO ()
main = print probe
