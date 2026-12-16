{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# LANGUAGE BlockArguments   #-}
{-# LANGUAGE ConstraintKinds  #-}
{-# LANGUAGE DataKinds        #-}
{-# LANGUAGE ImplicitParams   #-}
{-# LANGUAGE RecordWildCards  #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax    #-}
{-# LANGUAGE ViewPatterns     #-}

module Data.Constraint.Rule.Plugin where

import Data.Constraint.Rule.Plugin.Cache
import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Equiv
import Data.Constraint.Rule.Plugin.Message
import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Plugin.Rule

import Control.Monad             (guard)
import Control.Monad.Trans.State (execStateT, runStateT)
import Data.Constraint           (Dict (..))
import Data.Maybe                (maybeToList)

plugin ∷ Plugin
plugin = defaultPlugin
  { tcPlugin = \_ → Just TcPlugin
    { tcPluginInit  = (,,) <$> findDefinitions <*> newCache <*> newMessages
    , tcPluginSolve = solve
    , tcPluginRewrite = const emptyUFM
    , tcPluginStop  = \(_, _, Dict) → reportMessages
    }
  , pluginRecompile = purePlugin
  }

solve ∷ (Dict Definitions, Dict Cache, Dict Messages) → EvBindsVar → [Ct] → [Ct] → TcPluginM TcPluginSolveResult
solve (Dict, Dict, Dict) evBinds givens wanteds = do
  Dict ← pure (findTraceKeys givens)

  trace @"Constraints" $
    hang (text "Givens:")   4 (ppr givens) $$
    hang (text "Wanteds:")  4 (ppr wanteds)

  Dict ← pure (findEqualities givens)
  let pprCo x = ppr x <+> text "∷" <+> ppr (coercionKind x)
  trace @"Equalities" (ppr (map pprCo ?equalities))

  (Dict, givens') ← findCached givens
  trace @"Cached" (ppr ?cached)

  (rules, givens'') ← findRules givens'
  trace @"Rules" (ppr rules)

  applyRules evBinds givens'' wanteds rules

applyRules ∷ (Definitions, Cached, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → [Rule] → TcPluginM TcPluginSolveResult
applyRules evBinds givens wanteds = go where
  go [] = pure (pluginOk [] [])
  go (rule@Rule {..} : rules) = case applyRule evBinds givens wanteds rule of
    [] → do
      trace @"Rules" (hang (text "Rule not applicable:") 4 (ppr rule))
      go rules
    apply:_ → do
      addUsedGREs (maybeToList ruleElt)
      apply

applyRule ∷ (Definitions, Cached, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → Rule → [TcPluginM TcPluginSolveResult]
applyRule _ _ wanteds rule@Rule { ruleGoal = IntroGoal template, .. } = do
  ct       ← wanteds
  (coe, σ) ← runStateT (match template (equivClass (ctPred ct))) ruleArgs
  pure do
    (σ', args) ← instantiate σ ruleVars
    evs ← traverse (newWanted (bumpCtLocDepth (ctLoc ct)) . substTyAddInScope σ') ruleCts
    trace @"Intro" $
      hang (text "Applying Intro") 4 (ppr rule) $$
      text "with" <+> ppr σ'

    let (_, _, openExpr) = mkRuleExpr ruleDef args (map ctEvExpr evs)
    openEv ← openDictExpr openExpr
    let castExpr = mkCast openEv (mkSubCo (mkSymCo coe))
    pure (pluginOk [(EvExpr castExpr, ct)] (map mkNonCanonical evs))
applyRule evBinds givens wanteds rule@Rule { ruleGoal = DerivGoal _, .. } = do
  guard (null wanteds)
  (evs, σ) ← runStateT (matchAny ruleCts (map (\ct → (equivClass (ctPred ct), ctEvidence ct)) givens)) ruleArgs
  args ← maybeToList (typeArgs σ ruleVars)
  let (goal, _, openExpr) =
        mkRuleExpr ruleDef args
          (map (\(ev, coe) → mkCast (ctEvExpr ev) (mkSubCo coe)) evs)
  guard (not (isCached goal))
  pure do
    trace @"Deriv" $
      hang (text "Applying Deriv") 4 (ppr rule) $$
      text "with" <+> ppr σ
    cachedExpr ← cached goal
    openEv ← openDictExpr openExpr
    cachedEv ← openDictExpr cachedExpr
    emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
applyRule evBinds givens wanteds rule@Rule { ruleGoal = SimplGoal lhs rhs, .. } = do
  let noWanteds = null wanteds
  ct ← if noWanteds then givens else wanteds

  child     ← children (ctPred ct)
  σ         ← execStateT (match lhs (equivClass child)) ruleArgs
  (evs, σ') ← runStateT (matchAny ruleCts (map (\c → (equivClass (ctPred c), ctEvidence c)) givens)) σ
  args ← maybeToList (typeArgs σ' ruleVars)
  let (goal, ruleExpr, openExpr) =
        mkRuleExpr ruleDef args
          (map (\(ev, coe) → mkCast (ctEvExpr ev) (mkSubCo coe)) evs)
  guard (not (isCached goal))
  pure do
    trace @"Simpl" $
      hang (text "Applying Simpl") 4 (ppr rule) $$
      text "with" <+> ppr σ'
    cachedExpr ← cached goal
    cachedEv ← openDictExpr cachedExpr
    case (noWanteds, getClassPredTys_maybe (ctPred ct)) of
      (True, Just _) → do
        let source = ctPred ct
            lhs' = substTyAddInScope σ' lhs
            rhs' = substTyAddInScope σ' rhs
            target = replaceType lhs' rhs' source
        if eqType source target
          then do
            openEv ← openDictExpr openExpr
            emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
          else do
            let coe = mkUnivCo (PluginProv "constraint-rules") Nominal source target
                castExpr = mkCast (ctEvExpr (ctEvidence ct)) (mkSubCo coe)
            forcedExpr ← forceDictExpr ruleExpr castExpr
            ev ← newGiven evBinds (ctLoc ct) target forcedExpr
            cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
            pure (pluginOk [] (map mkNonCanonical [ev, cachedGiven]))
      _ → do
        openEv ← openDictExpr openExpr
        emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds

mkRuleExpr ∷ Definitions ⇒ Var → [Type] → [EvExpr] → (Type, CoreExpr, CoreExpr)
mkRuleExpr ruleDef args evs =
  (goal, ruleExpr, OpenDictExpr [Type goal, Type goal, ruleExpr])
  where
    ruleExpr = Var ruleDef
      `mkTyApps` args
      `mkApps`   evs
    DictTy [goal] = exprType ruleExpr

openDictExpr ∷ CoreExpr → TcPluginM CoreExpr
openDictExpr dictExpr = caseDictExpr dictExpr Var

forceDictExpr ∷ CoreExpr → CoreExpr → TcPluginM CoreExpr
forceDictExpr dictExpr resultExpr = caseDictExpr dictExpr (const resultExpr)

caseDictExpr ∷ CoreExpr → (Var → CoreExpr) → TcPluginM CoreExpr
caseDictExpr dictExpr body = do
  let (dictTyCon, [goal]) = splitTyConApp (exprType dictExpr)
      [dictDataCon] = tyConDataCons dictTyCon
  evidence ← (`mkLocalId` goal) <$> newName (mkVarOcc "dict")
  pure (mkSingleAltCase dictExpr (mkWildValBinder (exprType dictExpr))
          (DataAlt dictDataCon) [evidence] (body evidence))

replaceType ∷ Type → Type → Type → Type
replaceType lhs rhs ty
  | eqType lhs ty = rhs
  | Just (tc, tys) ← splitTyConApp_maybe ty = mkTyConApp tc (map (replaceType lhs rhs) tys)
  | Just (f, x) ← splitAppTy_maybe ty = mkAppTy (replaceType lhs rhs f) (replaceType lhs rhs x)
  | otherwise = ty

typeArgs ∷ TCvSubst → [Var] → Maybe [Type]
typeArgs σ = traverse (lookupTyVar σ)

instantiate ∷ TCvSubst → [Var] → TcPluginM (TCvSubst, [Type])
instantiate σ = go σ [] where
  go σ' acc [] = pure (σ', reverse acc)
  go σ' acc (x:xs)
    | Just t ← lookupTyVar σ' x = go σ' (t:acc) xs
    | otherwise = do
        x' ← newFlexiTyVar (substTyAddInScope σ' (varType x))
        let t = mkTyVarTy x'
        go (extendTvSubstAndInScope σ' x t) (t:acc) xs

children ∷ Type → [Type]
children t = t : go t where
  go ∷ Type → [Type]
  go (splitAppTy_maybe    → Just (t₁, t₂)) = children t₁ ++ children t₂
  go (splitTyConApp_maybe → Just (_, ts))  = concatMap children ts
  go (splitFunTy_maybe    → Just (t₁, t₂)) = children t₁ ++ children t₂
  go (splitCastTy_maybe   → Just (t₁, _))  = children t₁
  go _                                     = []

emitGivens ∷ (Messages, TraceKeys) ⇒ EvBindsVar → CtLoc → [EvExpr] → [Ct] → TcPluginM TcPluginSolveResult
emitGivens evBinds loc givens [] = do
  evs ← traverse (\e → newGiven evBinds loc (exprType e) e) givens
  pure (pluginOk [] (map mkNonCanonical evs))
emitGivens _ loc givens wanteds = do
  let remap (EqPrimTy [x, y, z, w]) = HEqTy [x, y, z, w]
      remap t                       = t
      unmap (EqPrimTy tys) e = Var (classSCSelId heqClass 0) `mkTyApps` tys `mkApps` [e]
      unmap _ e = e
      outputs = map (remap . ctPred) wanteds
  (output, sel) ←
    case outputs of
      [t] → pure (t, \e _ _ → e)
      _   → do
        cls ← tcLookupClass (cTupleTyConName (length wanteds))
        pure (mkClassPred cls outputs, \e xs x →
          mkSingleAltCase
            e (mkWildValBinder (exprType e))
            (DataAlt (classDataCon cls)) xs
            (Var x))

  ev   ← newWanted loc (mkInvisFunTys (map exprType givens) output)
  vars ← traverse (\t → (`mkLocalId` t) <$> newName (mkVarOcc "x")) outputs
  let app = mkApps (ctEvExpr ev) givens
      evs = zipWith (\ct x → unmap (ctPred ct) (sel app vars x)) wanteds vars
  trace @"EmitGivens" $
    hang (text "Adding")    4 (ppr ev) $$
    hang (text "Replacing") 4 (ppr (map (\e → ppr e <+> text "∷" <+> ppr (exprType e)) evs))

  pure (pluginOk (zip (map EvExpr evs) wanteds) [mkNonCanonical ev])

pluginOk ∷ [(EvTerm, Ct)] → [Ct] → TcPluginSolveResult
pluginOk solved newCts = TcPluginSolveResult
  { tcPluginInsolubleCts = []
  , tcPluginSolvedCts = solved
  , tcPluginNewCts = newCts
  }
