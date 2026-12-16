{-# LANGUAGE AllowAmbiguousTypes  #-}
{-# LANGUAGE ConstraintKinds     #-}
{-# LANGUAGE ImplicitParams      #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE UnicodeSyntax       #-}
{-# LANGUAGE ViewPatterns        #-}

module Data.Constraint.Rule.Plugin.Message where

import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Trace

import Data.Bifunctor  (first, second)
import Data.Constraint (Dict (..))
import Data.Foldable   (traverse_)
import Data.IORef      (IORef, modifyIORef', newIORef, readIORef)
import Data.Proxy      (Proxy (..))
import GHC.TypeLits    (KnownSymbol, symbolVal)

type Messages = ?messages ∷ IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])

newMessages ∷ TcPluginM (Dict Messages)
newMessages = do
  ref ← tcPluginIO (newIORef ([], []))
  let ?messages = ref
  pure Dict

addErrorMessage ∷ Messages ⇒ SDoc → TcPluginM ()
addErrorMessage doc = do
  spn ← getSrcSpanM
  addErrorMessageAt spn doc

addErrorMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addErrorMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (first ((spn, doc):)))

addWarningMessage ∷ Messages ⇒ SDoc → TcPluginM ()
addWarningMessage doc = do
  spn ← getSrcSpanM
  addWarningMessageAt spn doc

addWarningMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addWarningMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (second ((spn, doc):)))

reportMessages ∷ Messages ⇒ TcPluginM ()
reportMessages = do
  flags ← getDynFlags
  let undup = foldr insert []

      atStart (srcSpanStart → toRealSrcLoc → Just loc) =
        srcLocLine loc == 1 && srcLocCol loc == 1
      atStart _ = False

      pick msg@(loc, _) msg'@(loc', _)
        | atStart loc || atStart loc' = [msg]
        | loc == loc'                 = [msg]
        | otherwise                   = [msg, msg']

      insert msg [] = [msg]
      insert msg@(_, doc) (msg'@(spn', doc'):msgs)
        | showSDoc flags doc == showSDoc flags doc' = pick msg msg' ++ msgs
        | otherwise = (spn', doc') : insert msg msgs

  (errs, warns) ← tcPluginIO (readIORef ?messages)
  traverse_ (uncurry addErrAt) (undup errs)
  traverse_ (uncurry (addWarnAt WarningWithoutFlag)) (undup warns)

type TraceKeys = (?traceKeys ∷ [(FastString, SrcSpan)])

findTraceKeys ∷ Definitions ⇒ [Ct] → Dict TraceKeys
findTraceKeys cts = let ?traceKeys = go cts in Dict where
  go [] = []
  go (ct:cts') = case ctPred ct of
    TraceTy [StrLitTy key] → (key, toSrcSpan (ctLocSpan (ctLoc ct))) : go cts'
    _                      → go cts'

trace ∷ ∀key. (KnownSymbol key, TraceKey key, Messages, TraceKeys) ⇒ SDoc → TcPluginM ()
trace doc = case lookup traceKey ?traceKeys of
  Just spn → addWarningMessageAt spn doc
  Nothing  → pure ()
  where traceKey = fsLit (symbolVal (Proxy @key))
