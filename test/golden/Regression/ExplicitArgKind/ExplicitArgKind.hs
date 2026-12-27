{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -dcore-lint #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

module ExplicitArgKind where

import Data.Constraint (Dict (Dict))
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.TH (spec)
import Data.Kind (Type)
import KindArgRules

-- | A given equality @Bool ~ B@ makes @'BB ∷ B@ kind-equivalent to @'BB ∷
-- Bool@, so @checkArgs@ accepts the explicit typed arguments. The supplied
-- argument should then be cast from its own kind to the rule variable's
-- declared kind, as the matcher already does for inferred variables; instead
-- it is passed raw to @cRule @Bool @'BB@, producing ill-kinded Core.
witness ∷ Bool ~ B ⇒ Dict (C 'BB)
witness = withIntro $(spec 'cRule [t|Bool|] [t|'BB|]) Dict
