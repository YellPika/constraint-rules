{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Data.Constraint.Rule.Plugin (plugin) where

import Data.Constraint.Rule.Plugin.Cache
import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Equiv
import Data.Constraint.Rule.Plugin.Message
import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Plugin.Rule

import Control.Monad
import Control.Monad.Trans.State
import Data.Constraint
import Data.Foldable (traverse_)

plugin ∷ Plugin
plugin =
  defaultPlugin
    { tcPlugin = \_ →
        Just
          TcPlugin
            { tcPluginInit = (,,) <$> findDefinitions <*> newCache <*> newMessages
            , tcPluginSolve = solve
            , tcPluginRewrite = const emptyUFM
            , tcPluginStop = \(_, _, Dict) → reportMessages
            }
    , pluginRecompile = purePlugin
    }

solve ∷ (Dict Definitions, Dict Cache, Dict Messages) → EvBindsVar → [Ct] → [Ct] → TcPluginM TcPluginSolveResult
solve (Dict, Dict, Dict) evBinds givens wanteds = do
  Dict ← pure (findTraceKeys givens)

  trace @"Constraints" $
    hang (text "Givens:") 4 (ppr givens)
      $$ hang (text "Wanteds:") 4 (ppr wanteds)

  Dict ← pure (findEqualities givens)
  let pprEquality x = ppr x <+> text "∷" <+> ppr (coercionKind x)
  trace @"Equalities" (ppr (map pprEquality ?equalities))

  (Dict, givens') ← findCached givens
  trace @"Cached" (ppr ?cached)

  (rules, givens'') ← findRules givens'
  trace @"Rules" (ppr rules)

  applyRules evBinds givens'' wanteds rules

data ApplyResult = ApplyResult
  { resultProgress ∷ Bool
  , resultAction ∷ TcPluginM TcPluginSolveResult
  }

applied ∷ TcPluginM TcPluginSolveResult → ApplyResult
applied = ApplyResult True

applyRules ∷ (Cached, Definitions, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → [Rule] → TcPluginM TcPluginSolveResult
applyRules evBinds givens wanteds = go
 where
  go [] = pure (pluginOk [] [])
  go (rule : rules) = do
    let results = applyRule evBinds givens wanteds rule
    case filter resultProgress results of
      [] → do
        traverse_ resultAction results
        trace @"Rules" (hang (text "Rule not applicable:") 4 (ppr rule))
        go rules
      apply : _ → do
        unsafeTcPluginTcM (addUsedGREs NoDeprecationWarnings (maybeToList (ruleElt rule)))
        resultAction apply

-- | The givens as goals to match rule premises against, each paired with the
-- evidence it carries.
givenGoals ∷ Equalities ⇒ [Ct] → [(EquivClass, CtEvidence)]
givenGoals = map (\ct → (equivClass (ctPred ct), ctEvidence ct))

-- | Cast evidence along the coercion its goal was reached by.
castEvidence ∷ (CtEvidence, Coercion) → CoreExpr
castEvidence (ev, coe) = mkCast (ctEvExpr ev) (mkSubCo coe)

applyRule ∷ (Cached, Definitions, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → Rule → [ApplyResult]
applyRule _ _ wanteds rule@Rule{ruleGoal = IntroGoal template goalCo, ..} = do
  ct ← wanteds
  (coe, matchState) ← runStateT (match template (equivClass (ctPred ct))) (initMatchState ruleArgs)
  let σ = castedSubst matchState
  pure
    ( applied do
        (σ', args) ← instantiate σ ruleVars
        evs ← traverse (wantedAt (bumpCtLocDepth (ctLoc ct)) . substTyAddInScope σ') ruleCts
        trace @"Intro" $
          hang (text "Applying Intro") 4 (ppr rule)
            $$ text "with"
              <+> ppr σ'

        let ruleExpr = mkRuleExpr ruleDef args (map ctEvExpr evs)
        openEv ← caseDictExpr ruleExpr Var
        -- The rule's evidence proves the goal as written, while the match
        -- connects its canonical form to the wanted; chain the goal's reduction
        -- in front of the match's coercion to get from written to wanted. The
        -- reduction is reflexive unless the goal mentions a reducible type
        -- family, and 'mkTransCo' then drops it, leaving the old cast.
        let castExpr = mkCast openEv (mkSubCo (mkTransCo (substCo σ' goalCo) (mkSymCo coe)))
        pure (pluginOk [(EvExpr castExpr, ct)] (map mkNonCanonical evs))
    )
applyRule evBinds givens wanteds rule@Rule{ruleGoal = DerivGoal _, ..} = do
  guard (not (null wanteds))
  (evs, matchState) ← runStateT (matchAny ruleCts (givenGoals givens)) (initMatchState ruleArgs)
  let σ = castedSubst matchState
  args ← maybeToList (typeArgs σ ruleVars)
  let ruleExpr = mkRuleExpr ruleDef args (map castEvidence evs)
      goal = dictGoal ruleExpr
  guard (not (isCached goal))
  pure
    ( applied do
        trace @"Deriv" $
          hang (text "Applying Deriv") 4 (ppr rule)
            $$ text "with"
              <+> ppr σ
        cachedExpr ← cached goal
        openEv ← caseDictExpr ruleExpr Var
        cachedEv ← caseDictExpr cachedExpr Var
        emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
    )
applyRule evBinds givens wanteds rule@Rule{ruleGoal = SimplGoal lhs rhs, ..} =
  successes ++ failures
 where
  noWanteds = null wanteds
  cts = if noWanteds then givens else wanteds
  lhsMatches =
    [ (ct, child, lhsState)
    | ct ← cts
    , child ← children (ctPred ct)
    , lhsState ← execStateT (match lhs (equivClass child)) (initMatchState ruleArgs)
    ]
  premiseMatches = runStateT (matchAny ruleCts (givenGoals givens))
  successes =
    [ ApplyResult
        { resultProgress = True
        , resultAction = do
            trace @"Simpl" $
              hang (text "Applying Simpl") 4 (ppr rule)
                $$ text "with"
                  <+> ppr σ'
            cachedExpr ← cached goal
            cachedEv ← caseDictExpr cachedExpr Var
            case (noWanteds, getClassPredTys_maybe source) of
              (True, Just _)
                | not (eqType source target) → do
                    -- Unpack the rule’s evidence and cast the original given’s evidence
                    -- by its equality witness, lifted through the structure of the
                    -- constraint. In Core:
                    --
                    --     case ruleExpr of
                    --       Dict dict -> case ruleWitness goal lhs' rhs' dict of
                    --         co -> cast givenExpr (SubCo (liftType (CoVarCo co) lhs' rhs' source))
                    --
                    -- Every occurrence of @lhs'@ inside @source@ is thereby rewritten
                    -- along the rule’s own proof, rather than along an unchecked
                    -- fabricated coercion.
                    Just (selExpr, coTy) ← pure (ruleWitness goal lhs' rhs')
                    coName ← unsafeTcPluginTcM (newName (mkVarOcc "ruleCo"))
                    let coVar = mkCoVar coName coTy
                        castExpr =
                          mkCast
                            (ctEvExpr (ctEvidence ct))
                            (mkSubCo (liftType (mkCoVarCo coVar) lhs' rhs' source))
                    rewrittenExpr ← caseDictExpr ruleExpr \dict →
                      Case (selExpr `mkApps` [Var dict]) coVar target [Alt DEFAULT [] castExpr]
                    ev ← newGiven evBinds (ctLoc ct) target rewrittenExpr
                    cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                    pure (pluginOk [] (map mkNonCanonical [ev, cachedGiven]))
              _ → do
                openEv ← caseDictExpr ruleExpr Var
                emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
        }
    | (ct, _, lhsState) ← lhsMatches
    , (evs, matchState) ← premiseMatches lhsState
    , let σ' = castedSubst matchState
          args = fromMaybe [] (typeArgs σ' ruleVars)
          ruleExpr = mkRuleExpr ruleDef args (map castEvidence evs)
          goal = dictGoal ruleExpr
          source = ctPred ct
          lhs' = substTyAddInScope σ' lhs
          rhs' = substTyAddInScope σ' rhs
          target = replaceType lhs' rhs' source
    , not (isCached goal)
    ]
  failures =
    [ ApplyResult
        { resultProgress = False
        , resultAction = do
            let σ = castedSubst lhsState
                premises = map (substTyAddInScope σ) ruleCts
                failedPremises =
                  case filter (not . entailed) premises of
                    [] → premises
                    ps → ps
                entailed p = any (\(ec, _) → not (null (runStateT (match p ec) lhsState))) (givenGoals givens)
            addWarningMessageAt (ctSpan ct) $
              hang
                (text "Rule" <+> quotes (ppr ruleDef) <+> text "could not discharge its premises:")
                4
                (vcat (map ppr failedPremises))
            pure (pluginOk [] [])
        }
    | not noWanteds
    , (ct, child, lhsState) ← lhsMatches
    , eqType child (ctPred ct)
    , null (premiseMatches lhsState)
    ]
mkRuleExpr ∷ Var → [Type] → [EvExpr] → CoreExpr
mkRuleExpr ruleDef args evs =
  Var ruleDef
    `mkTyApps` args
    `mkApps` evs

-- | The constraint a rule dictionary proves, which is the type argument of the
-- dictionary's type constructor.
dictGoal ∷ Definitions ⇒ CoreExpr → Type
dictGoal ruleExpr = goal
 where
  DictTy [goal] = exprType ruleExpr

caseDictExpr ∷ CoreExpr → (Var → CoreExpr) → TcPluginM CoreExpr
caseDictExpr dictExpr body = do
  let dictTy = exprType dictExpr
      (dictTyCon, [goal]) = splitTyConApp dictTy
      [dictDataCon] = tyConDataCons dictTyCon
  dict ← (`localId` goal) <$> unsafeTcPluginTcM (newName (mkVarOcc "dict"))
  pure
    ( mkSingleAltCase
        dictExpr
        (valBinder dictTy)
        (DataAlt dictDataCon)
        [dict]
        (body dict)
    )

replaceType ∷ Type → Type → Type → Type
replaceType lhs rhs ty
  | eqType lhs ty = rhs
  | Just (tc, tys) ← splitTyConApp_maybe ty =
      let tvs = tyConTyVars tc
          tys' = map (replaceType lhs rhs) tys
       in mkTyConApp tc (fixKindArgs tvs tys')
  | Just (f, x) ← splitAppTy_maybe ty = mkAppTy (replaceType lhs rhs f) (replaceType lhs rhs x)
  | otherwise = ty

-- | The superclass selector that extracts the nominal equality witness from a
-- rule’s dictionary, instantiated at the rule’s equality types, alongside the
-- type of that witness. Supports both @(~)@ and @(~~)@ rule goals.
ruleWitness ∷ Type → Type → Type → Maybe (CoreExpr, Type)
ruleWitness (HEqTy [_, _, _, _]) lhs rhs =
  Just (mkSel (classSCSelId heqClass 0) [typeKind lhs, typeKind rhs, lhs, rhs])
ruleWitness (EqTy [_, _, _]) lhs rhs =
  Just (mkSel (classSCSelId eqClass 0) [typeKind lhs, lhs, rhs])
ruleWitness _ _ _ = Nothing

-- | Instantiate a selector at the given types, returning it alongside the
-- type of the witness it computes.
mkSel ∷ Var → [Type] → (CoreExpr, Type)
mkSel sel tys =
  let selExpr = Var sel `mkTyApps` tys
   in (selExpr, snd (tcSplitPhiTy (exprType selExpr)))

-- | Lift a nominal equality @co ∷ lhs ~# rhs@ through the structure of @ty@,
-- mirroring 'replaceType': the result witnesses @ty ~# replaceType lhs rhs ty@.
liftType ∷ Coercion → Type → Type → Type → Coercion
liftType co lhs rhs ty
  | eqType lhs ty = co
  | Just (tc, tys) ← splitTyConApp_maybe ty =
      let tvs = tyConTyVars tc
          coes = map (liftType co lhs rhs) tys
       in mkTyConAppCo Nominal tc (fixKindCos tvs coes)
  | Just (f, x) ← splitAppTy_maybe ty = mkAppCo (liftType co lhs rhs f) (liftType co lhs rhs x)
  | otherwise = mkNomReflCo ty

-- | Dependents of the argument at index @i@: argument positions whose type is
-- exactly the variable bound at @i@.
dependents ∷ [TyVar] → Int → [Int]
dependents tvs i =
  let ty = mkTyVarTy (tvs !! i)
   in [ j
      | (j, tvj) ← zip [0 ..] tvs
      , j /= i
      , eqType (varType tvj) ty
      ]

-- | Fix kind arguments within a tycon’s binders while leaving any extra
-- arguments (from an over-applied type family, say) untouched. A kind argument
-- must follow the kind of the arguments it describes, so @kindOf@ recomputes
-- it from the argument that depends on it; arguments with no dependent keep
-- the value they were computed with. Only arguments present in @xs@ count as
-- dependents: a partially applied constructor omits its trailing arguments, and
-- a kind argument whose dependent is absent cannot have changed.
fixKinds ∷ [TyVar] → [a] → (a → a) → [a]
fixKinds tvs xs kindOf = zipWith f [0 ..] prefix ++ rest
 where
  (prefix, rest) = splitAt (length tvs) xs
  present = length xs
  f i x = case filter (< present) (dependents tvs i) of
    j : _ → kindOf (xs !! j)
    [] → x

fixKindArgs ∷ [TyVar] → [Type] → [Type]
fixKindArgs tvs tys = fixKinds tvs tys typeKind

-- | Coercion counterpart of 'fixKindArgs'.
fixKindCos ∷ [TyVar] → [Coercion] → [Coercion]
fixKindCos tvs coes = fixKinds tvs coes mkKindCo

typeArgs ∷ TCvSubst → [Var] → Maybe [Type]
typeArgs = traverse . lookupTyVar

instantiate ∷ TCvSubst → [Var] → TcPluginM (TCvSubst, [Type])
instantiate σ = go σ []
 where
  go σ' acc [] = pure (σ', reverse acc)
  go σ' acc (x : xs)
    | Just t ← lookupTyVar σ' x = go σ' (t : acc) xs
    | otherwise = do
        x' ← newFlexiTyVar (substTyAddInScope σ' (varType x))
        let t = mkTyVarTy x'
        go (extendTvSubstAndInScope σ' x t) (t : acc) xs

children ∷ Type → [Type]
children t =
  t : case t of
    (splitAppTy_maybe → Just (t₁, t₂)) → children t₁ ++ children t₂
    (splitTyConApp_maybe → Just (_, ts)) → concatMap children ts
    (splitFunTy_maybe → Just (_, _, t₁, t₂)) → children t₁ ++ children t₂
    (splitCastTy_maybe → Just (t₁, _)) → children t₁
    _ → []

emitGivens ∷ (Messages, TraceKeys) ⇒ EvBindsVar → CtLoc → [EvExpr] → [Ct] → TcPluginM TcPluginSolveResult
emitGivens evBinds loc givens [] = do
  evs ← traverse (\e → newGiven evBinds loc (exprType e) e) givens
  pure (pluginOk [] (map mkNonCanonical evs))
emitGivens _ loc givens wanteds = do
  let remap (EqPrimTy [x, y, z, w]) = HEqTy [x, y, z, w]
      remap t = t
      unmap (EqPrimTy tys) e = Var (classSCSelId heqClass 0) `mkTyApps` tys `mkApps` [e]
      unmap _ e = e
      outputs = map (remap . ctPred) wanteds
  (output, sel) ←
    case outputs of
      [t] → pure (t, \e _ _ → e)
      _ → do
        tupleCls ← tcLookupClass (cTupleTyConName (length wanteds))
        pure
          ( mkClassPred tupleCls outputs
          , \e xs x →
              mkSingleAltCase
                e
                (valBinder (exprType e))
                (DataAlt (classDataCon tupleCls))
                xs
                (Var x)
          )

  ev ← newWanted loc (mkInvisFunTys (map exprType givens) output)
  vars ← traverse (\t → (`localId` t) <$> unsafeTcPluginTcM (newName (mkVarOcc "x"))) outputs
  let app = mkApps (ctEvExpr ev) givens
      evs = zipWith (\ct x → unmap (ctPred ct) (sel app vars x)) wanteds vars
  trace @"EmitGivens" $
    hang (text "Adding") 4 (ppr ev)
      $$ hang (text "Replacing") 4 (ppr (map (\e → ppr e <+> text "∷" <+> ppr (exprType e)) evs))

  pure (pluginOk (zip (map EvExpr evs) wanteds) [mkNonCanonical ev])

pluginOk ∷ [(EvTerm, Ct)] → [Ct] → TcPluginSolveResult
pluginOk solved newCts =
  TcPluginSolveResult
    { tcPluginInsolubleCts = []
    , tcPluginSolvedCts = solved
    , tcPluginNewCts = newCts
    }
