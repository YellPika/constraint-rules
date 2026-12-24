{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Constraint.Rule.Plugin.Message (
  Messages,
  addErrorMessageAt,
  addWarningMessageAt,
  reportMessages,
  TraceKeys,
  trace,
) where

import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Trace

import Data.Bifunctor
import Data.Foldable (traverse_)
import Data.IORef
import Data.Proxy
import GHC.TypeLits

type Messages = ?messages ∷ IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])

addErrorMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addErrorMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (first ((spn, doc) :)))

addWarningMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addWarningMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (second ((spn, doc) :)))

reportMessages ∷ Messages ⇒ TcPluginM ()
reportMessages = do
  flags ← unsafeTcPluginTcM getDynFlags
  let undup = foldr insert []

      atStart (srcSpanStart → RealSrcLoc loc _) =
        srcLocLine loc == 1 && srcLocCol loc == 1
      atStart _ = False

      pick msg@(loc, _) msg'@(loc', _)
        | atStart loc || atStart loc' || loc == loc' = [msg]
        | otherwise = [msg, msg']

      insert msg [] = [msg]
      insert msg@(_, doc) (msg'@(spn', doc') : msgs)
        | showSDoc flags doc == showSDoc flags doc' = pick msg msg' ++ msgs
        | otherwise = (spn', doc') : insert msg msgs

  (errs, warns) ← tcPluginIO (readIORef ?messages)
  traverse_ (uncurry pluginErrorAt) (undup errs)
  traverse_ (uncurry pluginWarnAt) (undup warns)

type TraceKeys = (?traceKeys ∷ [(FastString, SrcSpan)])

trace ∷ ∀ key. (KnownSymbol key, Messages, TraceKey key, TraceKeys) ⇒ SDoc → TcPluginM ()
trace doc = traverse_ (`addWarningMessageAt` doc) (lookup (fsLit (symbolVal (Proxy @key))) ?traceKeys)
