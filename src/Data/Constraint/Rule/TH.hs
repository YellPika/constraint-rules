{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MonoLocalBinds #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.TH (Rule (..), Spec (spec), ref) where

import Data.Class.Closed.TH
import Data.Coerce (coerce)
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

    -- The variadic instance takes the bracket's monad as a variable of
    -- its own, pinned by an equality in the context. An instance head
    -- that fixes it — @Spec (Q Type → a)@ — is never selected: matching
    -- it needs the class argument to determine the quote monad of a
    -- @[t| |]@ argument, and GHC defers that even when the instance is
    -- the single, fully concrete candidate, then reports the monad
    -- ambiguous (the limitation behind GHC proposal #246). A head with
    -- its own monad variable matches any bracket by bare unification,
    -- and the equality — which selection pushes into the context — is
    -- what determines it.
    class Spec a where
      spec ∷ Name → a
      spec name = specHelper name []

      specHelper ∷ Name → [Q Type] → a

    instance Spec (Q Type) where
      specHelper = specType

    instance Spec (Q Exp) where
      specHelper = specExp

    instance (Spec a, m ~ Q) ⇒ Spec (m Type → a) where
      specHelper name args arg = specHelper name (coerce arg : args)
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
