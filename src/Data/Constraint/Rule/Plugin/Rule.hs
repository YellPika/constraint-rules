{-# LANGUAGE BlockArguments    #-}
{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards   #-}
{-# LANGUAGE TupleSections     #-}
{-# LANGUAGE TypeApplications  #-}
{-# LANGUAGE UnicodeSyntax     #-}
{-# LANGUAGE ViewPatterns      #-}

module Data.Constraint.Rule.Plugin.Rule (
  Rule (..), RuleGoal (..), findRules
) where

import Data.Constraint.Rule
import Data.Constraint.Rule.Plugin.Definitions
import Data.Constraint.Rule.Plugin.Equiv
import Data.Constraint.Rule.Plugin.Message
import Data.Constraint.Rule.Plugin.Prelude     hiding (empty)

import Control.Applicative       (empty)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Function             (on)
import Data.List                 (nub, sort, sortBy)
import Data.Maybe                (mapMaybe)
import GHC.Core.TyCo.FVs         (tyCoVarsOfTypesList)

data Rule = Rule {
  ruleDef  ∷ Var,
  ruleArgs ∷ TCvSubst,
  ruleVars ∷ [Var],
  ruleCts  ∷ [Type],
  ruleGoal ∷ RuleGoal,
  ruleLoc  ∷ CtLoc,
  ruleElt  ∷ Maybe GlobalRdrElt
}

instance Outputable Rule where
  ppr Rule {..} =
    ppr ruleDef <+> ppr (mapMaybe (\var → (,) var <$> lookupTyVar ruleArgs var) ruleVars) <+> "∷" <+>
    "∀" <+> ppr ruleVars <+>
    "." <+> ppr ruleCts  <+>
    "⇒" <+> ppr ruleGoal

ruleName ∷ Rule → Name
ruleName = varName . ruleDef

ruleUsage ∷ Rule → RuleUsage
ruleUsage = ruleGoalKind . ruleGoal

data RuleGoal
  = IntroGoal Type
  | DerivGoal Type
  | SimplGoal Type Type

instance Outputable RuleGoal where
  ppr (IntroGoal goal)    = ppr goal                    <+> "(Intro)"
  ppr (DerivGoal goal)    = ppr goal                    <+> "(Deriv)"
  ppr (SimplGoal lhs rhs) = ppr lhs <+> "~" <+> ppr rhs <+> "(Simpl)"

ruleGoalKind ∷ RuleGoal → RuleUsage
ruleGoalKind (IntroGoal _)   = Intro
ruleGoalKind (DerivGoal _)   = Deriv
ruleGoalKind (SimplGoal _ _) = Simpl

findRules ∷ (Definitions, Equalities, Messages, TraceKeys) ⇒ [Ct] → TcPluginM ([Rule], [Ct])
findRules givens = do
  ignored               ← findIgnored givens
  (specifieds, givens') ← findSpecifiedRules givens
  defaults              ← findDefaultRules
  let defaults' =
        filter (\rule → (ruleUsage rule, ruleName rule) `notElem` ignored) defaults
      -- Specified rules take precedence over default rules. Ignore constraints
      -- only suppress default rules; explicitly requested rules still apply.
      rules = sortBy (compare `on` ruleUsage) (specifieds ++ defaults')
  pure (rules, givens')

findIgnored ∷ (Definitions, Equalities, Messages) ⇒ [Ct] → TcPluginM [(RuleUsage, Name)]
findIgnored = mapMaybeM \ct -> go (toSrcSpan (ctLocSpan (ctLoc ct))) (ctPred ct) where
  go spn (IgnoreTy [RuleUsageTy kind, RuleNameTy [StrLitTy md, StrLitTy var]]) =
    fmap (kind,) <$> lookupName spn md var
  go spn t@(IgnoreTy _) = do
    addErrorMessageAt spn (hang "Malformatted Ignore constraint:" 4 (ppr t))
    pure Nothing
  go _ _ = pure Nothing

findSpecifiedRules ∷ (Definitions, Equalities, Messages, TraceKeys) ⇒ [Ct] → TcPluginM ([Rule], [Ct])
findSpecifiedRules = loop where
  loop [] = pure ([], [])
  loop (ct:cts) = do
    result ← go ct
    (rules, cts') ← loop cts
    pure $ case result of
      Just rule → (rule:rules, cts')
      Nothing   → (rules, ct:cts')

  go ct@(ctPred → t@(UseTy [RuleUsageTy kind, RuleSpecTy [RuleNameTy [StrLitTy md, StrLitTy nm], RuleArgListTy args]])) = runMaybeT do
    let spn = toSrcSpan (ctLocSpan (ctLoc ct))
    name ← MaybeT (lookupName spn md nm)
    Rule { ruleArgs = _, ..} ← MaybeT (makeRule Nothing (ctLoc ct) kind name)
    let ruleArgs = mkTvSubstPrs (zip ruleVars args)
    checkArgs spn emptyTCvSubst t ruleVars args
    pure Rule {..}
  go ct@(ctPred → t@(UseTy _)) = do
    addErrorMessageAt (toSrcSpan (ctLocSpan (ctLoc ct))) (hang "Malformatted Use constraint:" 4 (ppr t))
    pure Nothing
  go _ = pure Nothing

findDefaultRules ∷ (Definitions, Messages, TraceKeys) ⇒ TcPluginM [Rule]
findDefaultRules = do
  topEnv ← getTopEnv
  annEnv ← tcPluginIO (prepareAnnotations topEnv Nothing)
  let getAnns ∷ Name → [RuleUsage]
      getAnns = nub . sort . findAnns deserializeWithData annEnv . NamedTarget

  (gblEnv, _) ← getEnvs

  let elts   = filter (not . isLocalGRE) (occEnvElts (tcg_rdr_env gblEnv))
      named  = [(elt, grePrintableName elt) | elt <- elts]
      annotd = [(elt, name, kind) | (elt, name) <- named, kind <- getAnns name]
  trace @"Annotations" (ppr annotd)

  locd ← traverse (\(elt, name, kind) → (,,,) elt name kind <$> getCtLocM (OccurrenceOf name) Nothing) annotd
  mapMaybeM (\(elt, name, kind, loc) → makeRule (Just elt) loc kind name) locd

makeRule ∷ (Definitions, Messages, TraceKeys) ⇒ Maybe GlobalRdrElt → CtLoc → RuleUsage → Name → TcPluginM (Maybe Rule)
makeRule ruleElt ruleLoc kind name = runMaybeT do
  ruleDef ← MaybeT (lookupVar name)
  spn ← lift (ruleSpan ruleElt ruleLoc name)
  (ruleVars, ruleCts, goalTy) ← parseRuleType ruleElt spn name (varType ruleDef)
  let ruleArgs = emptyTCvSubst
  ruleGoal ← parseRuleGoal ruleElt spn name kind goalTy
  checkRuleVars ruleElt spn name kind ruleVars ruleCts ruleGoal
  pure Rule {..}

-- | Uses the definition site for imported default rules, falling back to the
-- current source location when that span is unavailable (for example, for
-- rules from external packages). Explicit rule requests use the request site.
ruleSpan ∷ Maybe GlobalRdrElt → CtLoc → Name → TcPluginM SrcSpan
ruleSpan (Just _) _ name
  | isGoodSrcSpan spn = pure spn
  | otherwise         = getSrcSpanM
  where spn = nameSrcSpan name
ruleSpan Nothing loc _ = pure (toSrcSpan (ctLocSpan loc))

-- | Malformed default rules must not break modules that merely import them.
addRuleDiagnostic ∷ Messages ⇒ Maybe GlobalRdrElt → SrcSpan → SDoc → TcPluginM ()
addRuleDiagnostic ruleElt spn doc = case ruleElt of
  Just _ → do
    (gblEnv, _) ← getEnvs
    addWarningMessageAt spn $
      doc $$ (text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv))
  Nothing → addErrorMessageAt spn doc

parseRuleType ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → Type → MaybeT TcPluginM ([Var], [Type], Type)
parseRuleType _ _ _ (tcSplitForAllTys → (vars, tcSplitPhiTy → (cts, DictTy [t]))) = pure (vars, cts, t)
parseRuleType ruleElt spn name t = do
  lift . addRuleDiagnostic ruleElt spn $
    hang "Malformatted Use constraint:" 4 (ppr name <+> "∷" <+> ppr t)
  empty

parseRuleGoal ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → RuleUsage → Type → MaybeT TcPluginM RuleGoal
parseRuleGoal _ _ _ Intro ct                       = pure (IntroGoal ct)
parseRuleGoal _ _ _ Deriv ct                       = pure (DerivGoal ct)
parseRuleGoal _ _ _ Simpl (EqTy [_, lhs, rhs])     = pure (SimplGoal lhs rhs)
parseRuleGoal _ _ _ Simpl (HEqTy [_, _, lhs, rhs]) = pure (SimplGoal lhs rhs)
parseRuleGoal ruleElt spn name kind goal = do
  lift . addRuleDiagnostic ruleElt spn $
    hang ("Rule" <+> quotes (ppr name) <+> "has invalid" <+> ppr kind <+> "goal:") 4 (ppr goal)
  empty

-- | Ensures that every quantified variable of a derivation or simplification
-- rule can be determined by matching the rule.
checkRuleVars ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → RuleUsage → [Var] → [Type] → RuleGoal → MaybeT TcPluginM ()
checkRuleVars _ _ _ Intro _ _ _ = pure ()
checkRuleVars ruleElt spn name _ vars cts goal = do
  let matched = case goal of
        DerivGoal _     → cts
        SimplGoal lhs _ → lhs : cts
        IntroGoal _     → []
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
checkArgs spn σ t (var:vars) (arg:args) =
  if equivClass (typeKind arg) `contains` substTyAddInScope σ (varType var)
  then checkArgs spn (extendTvSubstAndInScope σ var arg) t vars args
  else do
    lift . addErrorMessageAt spn $
      hang "Malformatted Use constraint:" 4 (ppr t) $$
      hang "Expected an argument of type" 4 (ppr (varType var)) $$
      hang "but" 4 (ppr arg) $$
      hang "has type" 4 (ppr (typeKind arg))
    empty

lookupVar ∷ (Messages, TraceKeys) ⇒ Name → TcPluginM (Maybe Var)
lookupVar name = do
  local ← unsafeTcPluginTcM (tcLookupLcl_maybe name)
  case local of
    Just ATcId {..} → pure (Just tct_id)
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
