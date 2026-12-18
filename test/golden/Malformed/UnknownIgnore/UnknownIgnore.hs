{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module UnknownIgnore where

import Data.Constraint.Rule
import Data.Proxy (Proxy (Proxy))

-- | Suppressing a rule names the module that declares it.
unknownIgnore ∷ ()
unknownIgnore = ignoreIntro (Proxy @('RuleName "NoSuchModule" "noSuchRule")) ()
