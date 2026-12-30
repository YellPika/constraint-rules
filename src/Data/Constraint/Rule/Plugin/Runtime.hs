{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-missing-export-lists #-}

-- | __Internal module. Do not import it.__
--
-- Everything here is plumbing the plugin uses to remember which facts it has
-- already derived, and none of it means anything outside the plugin. The index
-- carried by 'Cached' is a position in a table the plugin fills in as it works,
-- so naming the class at all lets you hand the plugin an index it never
-- allocated, which makes GHC abort with an out-of-bounds error instead of
-- reporting a type error.
--
-- The module has to be exposed only because the plugin resolves these names by
-- module name when it starts up; that is a limitation of the lookup, not an
-- invitation to use them.
module Data.Constraint.Rule.Plugin.Runtime {-# WARNING "Data.Constraint.Rule.Plugin.Runtime is internal to the plugin: do not import it." #-}
where

import Data.Constraint
import GHC.TypeNats
import Unsafe.Coerce

-- | A marker the plugin uses to record that it has already derived a fact, keyed
-- by the fact's index in its own table. Do not write instances of it.
class Cached (s ∷ Nat)

-- | Evidence for 'Cached', whose value is irrelevant because 'Cached' has no
-- methods. Do not call it.
cached ∷ Dict (Cached s)
cached = unsafeCoerce (Dict @())
