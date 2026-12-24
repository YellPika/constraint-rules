{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Cache (
  Cache,
  cachedTerm,
  CachedSet,
  isCached,
) where

import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Prelude

import Data.IORef
import Data.List (findIndex)

type Cache = (?cache ∷ IORef [Type])

cachedTerm ∷ (Cache, Definitions) ⇒ Type → TcPluginM EvExpr
cachedTerm t =
  CachedExpr . (: []) . Type . NumLitTy . fromIntegral
    <$> tcPluginIO
      do
        cache ← readIORef ?cache
        case findIndex (eqType t) cache of
          Just i → pure i
          Nothing → length cache <$ writeIORef ?cache (cache ++ [t])

type CachedSet = (Cache, ?cached ∷ [Type])

isCached ∷ CachedSet ⇒ Type → Bool
isCached t = any (eqType t) ?cached
