{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}

-- | The module that imports the malformed default rule. The plugin collects
-- default rules while compiling this module, so this is where it notices that
-- the imported one is malformed and skips it; the warning itself points at the
-- declaration in "BadDefaultRule".
module MalformedDefault where

import BadDefaultRule (badRule)
import Data.Constraint.Rule.Trace (withTrace)

-- | The plugin collects default rules only where it has something to do, so
-- this use of a rule asks for the trace of the rules it collected, which also
-- shows the malformed one being skipped.
use ∷ ()
use = withTrace @"Annotations" (badRule @Int `seq` ())
