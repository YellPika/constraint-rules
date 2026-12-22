{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Prelude (
  module GHC,
  ctSpan,
  localId,
  pluginErrorAt,
  pluginWarnAt,
  srcSpanOf,
  TCvSubst,
  valBinder,
  wantedAt,
) where

import GHC.Builtin.Types.Prim as GHC
import GHC.Core.Class as GHC
import GHC.Core.FamInstEnv as GHC (normaliseType)
import GHC.Core.Predicate as GHC
import GHC.Core.Reduction as GHC (Reduction (reductionCoercion, reductionReducedType))
import GHC.Core.TyCo.Compare as GHC
import GHC.Data.Maybe as GHC
import GHC.Data.Pair as GHC
import qualified GHC.Data.Strict as GHC.Strict
import GHC.Iface.Load as GHC
import GHC.Plugins as GHC hiding (
  DefaultingPlugin,
  Failed,
  Messages,
  Rule,
  RuleName,
  Succeeded,
  TcPlugin,
  empty,
  getNamePprCtx,
  getSrcSpanM,
  msg,
 )
import GHC.Rename.Env as GHC
import GHC.Rename.Utils as GHC
import GHC.Tc.Errors.Types as GHC
import GHC.Tc.Instance.Family as GHC (tcGetFamInstEnvs)
import GHC.Tc.Plugin as GHC
import GHC.Tc.Types.Constraint as GHC
import GHC.Tc.Types.Evidence as GHC
import GHC.Tc.Types.Origin as GHC (CtOrigin (..))
import GHC.Tc.Utils.Env as GHC hiding (
  tcLookup,
  tcLookupClass,
  tcLookupDataCon,
  tcLookupGlobal,
  tcLookupId,
  tcLookupTyCon,
 )
import GHC.Tc.Utils.Monad as GHC hiding (
  DefaultingPlugin,
  getEnvs,
  getTopEnv,
  newUnique,
 )
import GHC.Tc.Utils.TcType as GHC
import GHC.Types.Error as GHC hiding (Messages)

type TCvSubst = Subst

pluginDiagnostic ∷ DiagnosticReason → SDoc → TcRnMessage
pluginDiagnostic reason doc =
  TcRnUnknownMessage (UnknownDiagnostic (const NoDiagnosticOpts) (mkPlainDiagnostic reason [] doc))

-- | Reports a plugin error at a specific source span.
pluginErrorAt ∷ SrcSpan → SDoc → TcPluginM ()
pluginErrorAt spn doc =
  unsafeTcPluginTcM
    (GHC.addErrAt spn (pluginDiagnostic ErrorWithoutFlag doc))

-- | Reports a plugin warning at a specific source span.
pluginWarnAt ∷ DiagnosticReason → SrcSpan → SDoc → TcPluginM ()
pluginWarnAt rsn spn doc =
  unsafeTcPluginTcM
    ( do
        ctx ← GHC.getNamePprCtx
        GHC.addMessages . singleMessage $
          MsgEnvelope
            { errMsgSpan = spn
            , errMsgContext = ctx
            , errMsgDiagnostic = pluginDiagnostic rsn doc
            , errMsgSeverity = SevWarning
            , errMsgReason = ResolvedDiagnosticReason rsn
            }
    )

-- | A local binder, with the argument flag the plugin always uses.
localId ∷ Name → Type → Var
localId n = GHC.mkLocalId n ManyTy

-- | A wildcard local binder, with the argument flag the plugin always uses.
valBinder ∷ Type → Var
valBinder = GHC.mkWildValBinder ManyTy

-- | Evidence for a fresh wanted constraint at the given location.
wantedAt ∷ CtLoc → Type → TcPluginM CtEvidence
wantedAt loc ty = (\ev → ev{ctev_loc = loc}) <$> GHC.newWanted loc ty

-- | The source span of a constraint location.
srcSpanOf ∷ CtLoc → SrcSpan
srcSpanOf loc = RealSrcSpan (ctLocSpan loc) GHC.Strict.Nothing

-- | The source span a constraint was made at.
ctSpan ∷ Ct → SrcSpan
ctSpan = srcSpanOf . ctLoc
