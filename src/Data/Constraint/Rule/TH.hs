{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.TH (Rule (..), Spec (spec, specWith), ref) where

import Data.Class.Closed.TH
import Data.Constraint.Rule
import Data.Proxy
import Language.Haskell.TH.Lib
import Language.Haskell.TH.Syntax

close
  [d|
    class Rule a where
      rule ∷ Name → Q a

    instance Rule Type where
      rule = ref

    instance Rule Exp where
      rule = ruleExp

    -- The argument list is taken whole rather than accumulated by a
    -- variadic @Spec a ⇒ Spec (Q Type → a)@ instance: GHC cannot select
    -- that instance from the argument, because the quote monad of a
    -- @[t| |]@ bracket is exactly the variable the instance would have
    -- to fix, so @$(spec 'name [t| T |])@ never elaborates (the
    -- limitation behind GHC proposal #246). Applied to a concrete
    -- '[Q Type]', the bracket's monad is pinned by ordinary
    -- unification, and only the result type is class-selected — which
    -- the splice context already determines.
    class Spec a where
      spec ∷ Name → a
      spec name = specWith name []

      specWith ∷ Name → [Q Type] → a

    instance Spec (Q Type) where
      specWith = specType

    instance Spec (Q Exp) where
      specWith = specExp
    |]

-- | Refers to the name of a rule, for use with NoIntro, NoDeriv, and NoSimpl.
--
-- For example, @ignoreIntro $(ref 'plusNat) Dict@ suppresses the default
-- @Intro@ rule named @plusNat@.
ref ∷ Name → Q Type
ref (Name (OccName name) (NameG VarName _ (ModName md))) = [t|'RuleName $(litT (strTyLit md)) $(litT (strTyLit name))|]
ref _ = error "ref: Expected top-level function name"

ruleExp ∷ Name → Q Exp
ruleExp name = [e|Proxy @($(ref name))|]

specType ∷ Name → [Q Type] → Q Type
specType name args = [t|'RuleSpec $(rule name) $(list (reverse args))|]

specExp ∷ Name → [Q Type] → Q Exp
specExp name args = [e|Proxy @($(specType name args))|]

list ∷ [Q Type] → Q Type
list [] = [t|'[]|]
list (x : xs) = [t|'RuleArg $x ': $(list xs)|]
