{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Constraint.Rule.Plugin.Rule (
  Rule (..),
  RuleGoal (..),
  findRules,
) where

import Data.Constraint.Rule
import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Equiv
import Data.Constraint.Rule.Plugin.Message
import Data.Constraint.Rule.Plugin.Prelude

import Control.Applicative
import Control.Monad.Trans.Class
import Data.Either
import Data.List

data Rule = Rule
  { ruleDef ∷ Var
  , ruleArgs ∷ TCvSubst
  , ruleVars ∷ [Var]
  , ruleCts ∷ [Type]
  , ruleGoal ∷ RuleGoal
  , ruleLoc ∷ CtLoc
  , ruleElt ∷ Maybe GlobalRdrElt
  }

instance Outputable Rule where
  ppr Rule{..} =
    ppr ruleDef
      <+> ppr (mapMaybe (\var → (,) var <$> lookupTyVar ruleArgs var) ruleVars)
      <+> "∷"
      <+> "∀"
      <+> ppr ruleVars
      <+> "."
      <+> ppr ruleCts
      <+> "⇒"
      <+> ppr ruleGoal

ruleUsage ∷ Rule → RuleUsage
ruleUsage Rule{ruleGoal = IntroGoal _ _} = Intro
ruleUsage Rule{ruleGoal = DerivGoal _} = Deriv
ruleUsage Rule{ruleGoal = SimplGoal _ _} = Simpl

data RuleGoal
  = -- | The goal a wanted is matched against, paired with a nominal coercion
    -- from the goal as written in the rule's type to the goal to match. The
    -- second is the canonical reduction of the first: applying the visible
    -- type family instances, mirroring what canonicalisation does to a wanted
    -- so that goals written with reducible type families, such as the @Symbol@
    -- rules' @(<=)@ that canonicalizes to @Assert (OrdCond (CmpNat …) …)@,
    -- can be matched against the canonical form of the wanted. It is reflexive
    -- when the goal is already in that form.
    IntroGoal Type Coercion
  | DerivGoal Type
  | SimplGoal Type Type

instance Outputable RuleGoal where
  ppr (IntroGoal goal _) = ppr goal <+> "(Intro)"
  ppr (DerivGoal goal) = ppr goal <+> "(Deriv)"
  ppr (SimplGoal lhs rhs) = ppr lhs <+> "~" <+> ppr rhs <+> "(Simpl)"

findRules ∷ (Definitions, Equalities, Messages, TraceKeys) ⇒ [Ct] → TcPluginM ([Rule], [Ct])
findRules givens = do
  ignored ← findIgnored givens
  (specifieds, givens') ← findSpecifiedRules givens
  defaults ← findDefaultRules
  let defaults' =
        filter (\rule → (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored) defaults
      -- Specified rules take precedence over default rules. Ignore constraints
      -- only suppress default rules; explicitly requested rules still apply.
      rules = sortOn ruleUsage (specifieds ++ defaults')
  pure (rules, givens')

findIgnored ∷ (Definitions, Equalities, Messages) ⇒ [Ct] → TcPluginM [(RuleUsage, Name)]
findIgnored = mapMaybeM \ct → go (ctSpan ct) (ctPred ct)
 where
  go spn (IgnoreTy [RuleUsageTy kind, RuleNameTy [StrLitTy md, StrLitTy var]]) =
    fmap (kind,) <$> lookupName spn md var
  go spn t@(IgnoreTy _) = do
    addErrorMessageAt spn (hang "Malformatted Ignore constraint:" 4 (ppr t))
    pure Nothing
  go _ _ = pure Nothing

findSpecifiedRules ∷ (Definitions, Equalities, Messages, TraceKeys) ⇒ [Ct] → TcPluginM ([Rule], [Ct])
findSpecifiedRules cts = do
  results ← traverse (\ct → maybe (Left ct) Right <$> go ct) cts
  let (cts', rules) = partitionEithers results
  pure (rules, cts')
 where
  go ct@(ctPred → t@(UseTy [RuleUsageTy kind, RuleSpecTy [RuleNameTy [StrLitTy md, StrLitTy nm], RuleArgListTy args]])) = runMaybeT do
    let spn = ctSpan ct
    name ← MaybeT (lookupName spn md nm)
    rule ← MaybeT (makeRule Nothing (ctLoc ct) kind name)
    let vars = ruleVars rule
    checkArgs spn emptySubst t vars args
    pure rule{ruleArgs = mkTvSubstPrs (zip vars args)}
  go ct@(ctPred → t@(UseTy _)) = do
    addErrorMessageAt (ctSpan ct) (hang "Malformatted Use constraint:" 4 (ppr t))
    pure Nothing
  go _ = pure Nothing

findDefaultRules ∷ (Definitions, Messages, TraceKeys) ⇒ TcPluginM [Rule]
findDefaultRules = do
  topEnv ← getTopEnv
  annEnv ← tcPluginIO (prepareAnnotations topEnv Nothing)
  let getAnns ∷ Name → [RuleUsage]
      getAnns = nub . sort . findAnns deserializeWithData annEnv . NamedTarget

  (gblEnv, _) ← getEnvs

  let elts = filter (not . isLocalGRE) (globalRdrEnvElts (tcg_rdr_env gblEnv))
      annotd =
        [ (elt, name, kind)
        | elt ← elts
        , let name = gre_name elt
        , kind ← getAnns name
        ]
  trace @"Annotations" (ppr annotd)

  mapMaybeM
    ( \(elt, name, kind) → do
        loc ← unsafeTcPluginTcM (getCtLocM (OccurrenceOf name) Nothing)
        makeRule (Just elt) loc kind name
    )
    annotd

makeRule ∷ (Definitions, Messages, TraceKeys) ⇒ Maybe GlobalRdrElt → CtLoc → RuleUsage → Name → TcPluginM (Maybe Rule)
makeRule ruleElt ruleLoc kind name = runMaybeT do
  ruleDef ← MaybeT (lookupVar name)
  spn ← lift (ruleSpan ruleElt ruleLoc name)
  (ruleVars, ruleCts, goalTy) ← parseRuleType ruleElt spn name (varType ruleDef)
  let ruleArgs = emptySubst
  ruleGoal ← parseRuleGoal ruleElt spn name kind goalTy
  checkRuleVars ruleElt spn name kind ruleVars ruleCts ruleGoal
  pure Rule{..}

-- | Uses the definition site for imported default rules, falling back to the
-- current source location when that span is unavailable (for example, for
-- rules from external packages). Explicit rule requests use the request site.
ruleSpan ∷ Maybe GlobalRdrElt → CtLoc → Name → TcPluginM SrcSpan
ruleSpan (Just _) _ name
  | isGoodSrcSpan spn = pure spn
  | otherwise = unsafeTcPluginTcM getSrcSpanM
 where
  spn = nameSrcSpan name
ruleSpan Nothing loc _ = pure (srcSpanOf loc)

-- | Malformed default rules must not break modules that merely import them.
addRuleDiagnostic ∷ Messages ⇒ Maybe GlobalRdrElt → SrcSpan → SDoc → TcPluginM ()
addRuleDiagnostic ruleElt spn doc = case ruleElt of
  Just _ → do
    (gblEnv, _) ← getEnvs
    addWarningMessageAt spn $
      doc $$ (text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv))
  Nothing → addErrorMessageAt spn doc

parseRuleType ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → Type → MaybeT TcPluginM ([Var], [Type], Type)
parseRuleType _ _ _ (tcSplitForAllTyVars → (vars, tcSplitPhiTy → (cts, DictTy [t]))) = pure (vars, cts, t)
parseRuleType ruleElt spn name t = do
  lift . addRuleDiagnostic ruleElt spn $
    hang "Malformatted Use constraint:" 4 (ppr name <+> "∷" <+> ppr t)
  empty

parseRuleGoal ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → RuleUsage → Type → MaybeT TcPluginM RuleGoal
-- Canonicalizes an @Intro@ goal the way canonicalisation reduces a wanted, so
-- that a goal written with a reducible type family can match an already
-- reduced wanted, and keeps the nominal reduction coercion to cast the rule's
-- evidence along. That coercion is reflexive when nothing reduces, and
-- 'mkTransCo' then drops it from the cast. The reduction is bounded: a goal
-- whose type family instances do not terminate within the step budget is
-- treated as inert rather than hanging compilation.
parseRuleGoal _ _ _ Intro ct = do
  env ← lift (unsafeTcPluginTcM tcGetFamInstEnvs)
  case boundedNormalise env ct of
    Just (Reduction co ct') → pure (IntroGoal ct' co)
    Nothing → empty
parseRuleGoal _ _ _ Deriv ct = pure (DerivGoal ct)
parseRuleGoal _ _ _ Simpl (EqTy [_, lhs, rhs]) = pure (SimplGoal lhs rhs)
parseRuleGoal _ _ _ Simpl (HEqTy [_, _, lhs, rhs]) = pure (SimplGoal lhs rhs)
parseRuleGoal ruleElt spn name kind goal = do
  lift . addRuleDiagnostic ruleElt spn $
    hang ("Rule" <+> quotes (ppr name) <+> "has invalid" <+> ppr kind <+> "goal:") 4 (ppr goal)
  empty

-- | Canonicalizes a type with 'normaliseType', provided a bounded structural
-- traversal first establishes that reducing its type family applications
-- terminates within the budget.
boundedNormalise ∷ FamInstEnvs → Type → Maybe Reduction
boundedNormalise env ct = do
  _ ← checkNormalises env normaliseBudget ct
  pure (normaliseType env Nominal ct)

-- | Maximum number of type family reductions attempted while checking that a
-- rule goal has a normal form.
normaliseBudget ∷ Int
normaliseBudget = 1000

-- | Checks that all type family applications reachable from a type reduce
-- within the given number of steps, returning the remaining budget.
checkNormalises ∷ FamInstEnvs → Int → Type → Maybe Int
checkNormalises env budget ty
  | budget < 0 = Nothing
  | Just ty' ← coreView ty = checkNormalises env budget ty'
  | Just (tc, tys) ← splitTyConApp_maybe ty = do
      budget' ← foldlM (checkNormalises env) budget tys
      case reduceTyFamApp_maybe env Nominal tc tys of
        Just (Reduction _ ty') → checkNormalises env (budget' - 1) ty'
        Nothing → pure budget'
  | Just (f, x) ← splitAppTy_maybe ty = do
      budget' ← checkNormalises env budget f
      checkNormalises env budget' x
  | Just (_, mult, arg, res) ← splitFunTy_maybe ty = do
      budget' ← checkNormalises env budget mult
      budget'' ← checkNormalises env budget' arg
      checkNormalises env budget'' res
  | Just (tv, body) ← splitForAllTyVar_maybe ty = do
      budget' ← checkNormalises env budget (varType tv)
      checkNormalises env budget' body
  | Just (ty', _) ← splitCastTy_maybe ty = checkNormalises env budget ty'
  | otherwise = pure budget

-- | Ensures that every quantified variable of a derivation or simplification
-- rule can be determined by matching the rule.
checkRuleVars ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → RuleUsage → [Var] → [Type] → RuleGoal → MaybeT TcPluginM ()
checkRuleVars _ _ _ Intro _ _ _ = pure ()
checkRuleVars ruleElt spn name _ vars cts goal = do
  let matched = case goal of
        DerivGoal _ → cts
        SimplGoal lhs _ → lhs : cts
        IntroGoal _ _ → []
      -- Include variable kinds so kind-only variables are also considered covered.
      covered = tyCoVarsOfTypesList (matched ++ map varType vars)
      missing = filter (`notElem` covered) vars
  if null missing
    then pure ()
    else do
      lift . addRuleDiagnostic ruleElt spn $
        hang ("Rule" <+> quotes (ppr name) <+> "has type variables that cannot be inferred by matching the rule:") 4 (ppr missing)
      empty

checkArgs ∷ (Equalities, Messages) ⇒ SrcSpan → TCvSubst → Type → [Var] → [Type] → MaybeT TcPluginM ()
checkArgs _ _ _ _ [] = pure ()
checkArgs spn _ t [] _ = do
  lift . addErrorMessageAt spn $
    hang "Too many arguments for use constraint:" 4 (ppr t)
  empty
checkArgs spn σ t (var : vars) (arg : args) =
  if equivClass (typeKind arg) `contains` substTyAddInScope σ (varType var)
    then checkArgs spn (extendTvSubstAndInScope σ var arg) t vars args
    else do
      lift . addErrorMessageAt spn $
        hang "Malformatted Use constraint:" 4 (ppr t)
          $$ hang "Expected an argument of type" 4 (ppr (varType var))
          $$ hang "but" 4 (ppr arg)
          $$ hang "has type" 4 (ppr (typeKind arg))
      empty

lookupVar ∷ (Messages, TraceKeys) ⇒ Name → TcPluginM (Maybe Var)
lookupVar name = do
  local ← unsafeTcPluginTcM (tcLookupLcl_maybe name)
  case local of
    Just ATcId{..} → pure (Just tct_id)
    _ → do
      global ← unsafeTcPluginTcM (tcLookupImported_maybe name)
      case global of
        Succeeded (AnId x) → pure (Just x)
        _ → do
          trace @"Lookup" ("Could not lookup variable" <+> ppr name)
          pure Nothing

lookupName ∷ Messages ⇒ SrcSpan → FastString → FastString → TcPluginM (Maybe Name)
lookupName spn mdName occ = do
  result ← findImportedModule (mkModuleNameFS mdName) NoPkgQual
  case result of
    Found _ md → Just <$> lookupOrig md (mkVarOccFS occ)
    FoundMultiple _ → do
      addErrorMessageAt spn ("Found multiple modules named" <+> quotes (ppr mdName))
      pure Nothing
    _ → do
      addErrorMessageAt spn ("Could not find a module named" <+> quotes (ppr mdName))
      pure Nothing
