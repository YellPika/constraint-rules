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
{-# OPTIONS_GHC -fdefer-type-errors #-}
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
-- pending wanteds a single pass of the rule rewrites both, yielding @C A@ and
-- @D A@. The solver must keep every successful application of a rule: if it
-- keeps only the first, @D (F A)@ is left unrevised and @dVal (Proxy @A)@
-- cannot be deduced.
probe ∷ ()
probe =
  withDict givenC
    $ withDict givenD
    $ withSimpl
      $(spec 'unwrap)
      (cVal (Proxy @A) `seq` dVal (Proxy @A) `seq` ())

main ∷ IO ()
main = print probe
