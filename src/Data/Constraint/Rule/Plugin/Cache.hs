{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Cache (
  Cache,
  newCache,
  typeIndex,
  indexType,
  cached,
  Cached,
  isCached,
  findCached,
) where

import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Prelude

import Data.Constraint
import Data.Either
import Data.IORef
import Data.List

type Cache = (?cache ∷ IORef [Type])

newCache ∷ TcPluginM (Dict Cache)
newCache = tcPluginIO do
  ref ← newIORef []
  let ?cache = ref
  pure Dict

typeIndex ∷ Cache ⇒ Type → TcPluginM Integer
typeIndex t = tcPluginIO do
  cache ← readIORef ?cache
  case findIndex (eqType t) cache of
    Just i → pure (fromIntegral i)
    Nothing → do
      writeIORef ?cache (cache ++ [t])
      pure (fromIntegral (length cache))

indexType ∷ Cache ⇒ Integer → TcPluginM Type
indexType i = tcPluginIO do
  cache ← readIORef ?cache
  pure (cache !! fromIntegral i)

cached ∷ (Cache, Definitions) ⇒ Type → TcPluginM EvExpr
cached t = do
  i ← typeIndex t
  pure (CachedExpr [Type (NumLitTy i)])

type Cached = (Cache, ?cached ∷ [Type])

isCached ∷ Cached ⇒ Type → Bool
isCached t = any (eqType t) ?cached

findCached ∷ (Cache, Definitions) ⇒ [Ct] → TcPluginM (Dict Cached, [Ct])
findCached cts = do
  results ← traverse getCached cts
  let (tys, cts') = partitionEithers results
  let ?cached = tys
  pure (Dict, cts')
 where
  getCached ct = case ctPred ct of
    CachedTy [NumLitTy i] → Left <$> indexType i
    _ → pure (Right ct)
