{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UnicodeSyntax #-}

module Data.Constraint.Rule.Plugin.Prelude (
  module GHC,
  addErrAt,
  addUsedGREs,
  addWarnAt,
  emptyTCvSubst,
  getCtLocM,
  getDynFlags,
  getSrcSpanM,
  grePrintableName,
  occEnvElts,
  TCvSubst,
  mkInvisFunTys,
  mkLocalId,
  mkWildValBinder,
  newName,
  newWanted,
  splitFunTy_maybe,
  tcSplitForAllTys,
  srcSpanOf,
  ctSpan,
  toRealSrcLoc,
  toSrcSpan,
) where

import GHC.Plugins as GHC (
  Alt (..),
  AltCon (..),
  AnnTarget (..),
  Coercion,
  CoreExpr,
  DynFlags,
  Expr (..),
  FastString,
  GlobalRdrElt,
  Name,
  OccName,
  Outputable (..),
  Plugin (..),
  RealSrcLoc,
  RealSrcSpan,
  Role (..),
  SDoc,
  SrcLoc (..),
  SrcSpan (..),
  TyCon,
  TyVar,
  Type,
  TypeOrKind,
  Var,
  cTupleTyConName,
  classDataCon,
  coercionKind,
  defaultPlugin,
  deserializeWithData,
  eqTyCon,
  exprType,
  extendTvSubstAndInScope,
  findAnns,
  fsLit,
  getTyVar_maybe,
  hang,
  heqClass,
  heqTyCon,
  isGoodSrcSpan,
  isLocalGRE,
  isNumLitTy,
  isStrLitTy,
  lookupTyVar,
  mkAppCo,
  mkAppTy,
  mkApps,
  mkCast,
  mkCoVar,
  mkCoVarCo,
  mkKindCo,
  mkModuleNameFS,
  mkNomReflCo,
  mkNumLitTy,
  mkSingleAltCase,
  mkSubCo,
  mkSymCo,
  mkTransCo,
  mkTvSubstPrs,
  mkTyApps,
  mkTyConApp,
  mkTyConAppCo,
  mkTyVarTy,
  mkVarOcc,
  mkVarOccFS,
  nameSrcSpan,
  prepareAnnotations,
  promotedConsDataCon,
  promotedNilDataCon,
  purePlugin,
  quotes,
  splitAppTy_maybe,
  splitCastTy_maybe,
  splitTyConApp,
  splitTyConApp_maybe,
  srcLocCol,
  srcLocLine,
  srcSpanStart,
  substTyAddInScope,
  text,
  tyConDataCons,
  tyConTyVars,
  typeKind,
  varName,
  varType,
  ($$),
  (<+>),
  pattern Case,
 )

import GHC.Tc.Plugin as GHC (
  FindResult (..),
  TcPluginM,
  findImportedModule,
  getEnvs,
  getTopEnv,
  lookupOrig,
  newFlexiTyVar,
  newGiven,
  tcLookupClass,
  tcPluginIO,
  unsafeTcPluginTcM,
 )

import GHC.Tc.Types.Constraint as GHC (
  Ct,
  CtEvidence (..),
  CtLoc,
  bumpCtLocDepth,
  ctEvCoercion,
  ctEvExpr,
  ctEvidence,
  ctLoc,
  ctLocSpan,
  ctPred,
  mkNonCanonical,
 )

import GHC.Tc.Utils.Monad as GHC (
  TcGblEnv (..),
  TcPlugin (..),
  TcTyThing (..),
  addMessages,
  getNamePprCtx,
  mapMaybeM,
 )

import GHC.Builtin.Types as GHC (eqClass)
import GHC.Builtin.Types.Prim as GHC (eqPrimTyCon)
import GHC.Core.Class as GHC (classSCSelId)
import GHC.Core.Predicate as GHC (
  getClassPredTys_maybe,
  getEqPredRole,
  isEqPrimPred,
  mkClassPred,
 )
import GHC.Core.TyCo.Compare as GHC (eqType)
import GHC.Core.TyCo.Subst as GHC (Subst, emptySubst)
import GHC.Core.Type as GHC (pattern ManyTy)
import GHC.Data.Maybe as GHC (MaybeErr (..))
import GHC.Data.Pair as GHC (Pair (..))
import qualified GHC.Data.Strict as GHC.Strict
import GHC.Driver.Ppr as GHC (showSDoc)
import GHC.Iface.Load as GHC (tcLookupImported_maybe)
import GHC.Rename.Utils as GHC (DeprecationWarnings (..))
import GHC.Tc.Errors.Types as GHC (TcRnMessage (..))
import GHC.Tc.Types as GHC (TcPluginSolveResult (..))
import GHC.Tc.Types.Evidence as GHC (EvBindsVar, EvExpr, EvTerm (..))
import GHC.Tc.Types.Origin as GHC (CtOrigin (..))
import GHC.Tc.Utils.Env as GHC (tcLookupLcl_maybe)
import GHC.Tc.Utils.TcType as GHC (tcSplitPhiTy)
import GHC.Types.Error as GHC (
  Diagnostic (..),
  DiagnosticOpts,
  DiagnosticReason (..),
  HasDefaultDiagnosticOpts (..),
  MsgEnvelope (..),
  ResolvedDiagnosticReason (..),
  Severity (..),
  UnknownDiagnostic (..),
  mkDecorated,
  singleMessage,
 )
import GHC.Types.Name.Reader as GHC (GlobalRdrEnv, globalRdrEnvElts)
import GHC.Types.PkgQual as GHC (PkgQual (..))
import GHC.Types.TyThing as GHC (TyThing (..))
import GHC.Types.Unique.FM as GHC (emptyUFM)

import qualified GHC.Plugins as GHC.Internal hiding (
  getSrcSpanM,
 )
import qualified GHC.Rename.Env as GHC.Internal
import qualified GHC.Tc.Plugin as GHC.Internal
import qualified GHC.Tc.Utils.Monad as GHC.Internal
import qualified GHC.Tc.Utils.TcType as GHC.Internal

data PluginDiagnostic = PluginDiagnostic WarnReason SDoc
newtype PluginDiagnosticOpts = PluginDiagnosticOpts ()

instance HasDefaultDiagnosticOpts PluginDiagnosticOpts where
  defaultOpts = PluginDiagnosticOpts ()

instance Diagnostic PluginDiagnostic where
  type DiagnosticOpts PluginDiagnostic = PluginDiagnosticOpts
  diagnosticMessage _ (PluginDiagnostic _ msg) = mkDecorated [msg]
  diagnosticReason (PluginDiagnostic reason _) = reason
  diagnosticHints _ = []
  diagnosticCode _ = Nothing

pluginDiagnostic ∷ WarnReason → SDoc → GHC.TcRnMessage
pluginDiagnostic reason msg =
  GHC.TcRnUnknownMessage
    (UnknownDiagnostic (const (PluginDiagnosticOpts ())) (PluginDiagnostic reason msg))

type TCvSubst = Subst
type WarnReason = DiagnosticReason

emptyTCvSubst ∷ TCvSubst
emptyTCvSubst = emptySubst

occEnvElts ∷ GlobalRdrEnv → [GlobalRdrElt]
occEnvElts = globalRdrEnvElts

addErrAt ∷ SrcSpan → SDoc → TcPluginM ()
addErrAt spn msg =
  unsafeTcPluginTcM
    (GHC.Internal.addErrAt spn (pluginDiagnostic ErrorWithoutFlag msg))

addUsedGREs ∷ [GlobalRdrElt] → TcPluginM ()
addUsedGREs xs =
  unsafeTcPluginTcM
    (GHC.Internal.addUsedGREs GHC.NoDeprecationWarnings xs)

addWarnAt ∷ WarnReason → SrcSpan → SDoc → TcPluginM ()
addWarnAt rsn spn msg =
  unsafeTcPluginTcM
    ( do
        ctx ← getNamePprCtx
        GHC.Internal.addMessages . singleMessage $
          MsgEnvelope
            { errMsgSpan = spn
            , errMsgContext = ctx
            , errMsgDiagnostic = pluginDiagnostic rsn msg
            , errMsgSeverity = SevWarning
            , errMsgReason = ResolvedDiagnosticReason rsn
            }
    )

getCtLocM ∷ CtOrigin → Maybe TypeOrKind → TcPluginM CtLoc
getCtLocM x y = unsafeTcPluginTcM (GHC.Internal.getCtLocM x y)

getDynFlags ∷ TcPluginM DynFlags
getDynFlags = unsafeTcPluginTcM GHC.Internal.getDynFlags

getSrcSpanM ∷ TcPluginM SrcSpan
getSrcSpanM = unsafeTcPluginTcM GHC.Internal.getSrcSpanM

grePrintableName ∷ GlobalRdrElt → Name
grePrintableName = GHC.Internal.gre_name

mkInvisFunTys ∷ [Type] → Type → Type
mkInvisFunTys = GHC.Internal.mkInvisFunTys

mkLocalId ∷ Name → Type → Var
mkLocalId n = GHC.Internal.mkLocalId n ManyTy

mkWildValBinder ∷ Type → Var
mkWildValBinder = GHC.Internal.mkWildValBinder ManyTy

newName ∷ OccName → TcPluginM Name
newName x = unsafeTcPluginTcM (GHC.Internal.newName x)

newWanted ∷ CtLoc → Type → TcPluginM CtEvidence
newWanted loc ty = (\ev → ev{ctev_loc = loc}) <$> GHC.Internal.newWanted loc ty

{-# ANN splitFunTy_maybe "HLint: ignore Use camelCase" #-}
splitFunTy_maybe ∷ Type → Maybe (Type, Type)
splitFunTy_maybe t = (\(_, _, arg, res) → (arg, res)) <$> GHC.Internal.splitFunTy_maybe t

tcSplitForAllTys ∷ Type → ([Var], Type)
tcSplitForAllTys = GHC.Internal.tcSplitForAllTyVars

toRealSrcLoc ∷ SrcLoc → Maybe RealSrcLoc
toRealSrcLoc (RealSrcLoc x _) = Just x
toRealSrcLoc _ = Nothing

toSrcSpan ∷ RealSrcSpan → SrcSpan
toSrcSpan x = RealSrcSpan x GHC.Strict.Nothing

-- | The source span of a constraint location.
srcSpanOf ∷ CtLoc → SrcSpan
srcSpanOf = toSrcSpan . ctLocSpan

-- | The source span a constraint was made at.
ctSpan ∷ Ct → SrcSpan
ctSpan = srcSpanOf . ctLoc
