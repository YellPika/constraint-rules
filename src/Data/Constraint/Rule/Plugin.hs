{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Data.Constraint.Rule.Plugin (plugin) where

import Data.Constraint.Rule
import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Plugin.Runtime
import Data.Constraint.Rule.Trace

import Control.Applicative
import Control.Monad
import Control.Monad.Trans.Class
import Control.Monad.Trans.State
import Data.Bifunctor
import Data.Constraint
import Data.Either (partitionEithers)
import Data.Foldable (traverse_)
import Data.IORef
import Data.List (findIndex, nub, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), head, toList)
import Data.Proxy
import GHC.Definitions.TH
import GHC.TypeLits
import Prelude hiding (head)

makeDefinitions
  [ ''Dict
  , ''Use
  , ''Ignore
  , 'Intro
  , 'Deriv
  , 'Simpl
  , 'RuleArg
  , 'RuleName
  , 'RuleSpec
  , ''Cached
  , 'cached
  , ''Trace
  ]

makePattern "DictTy" 'dictTyCon
makePattern "UseTy" 'useClass
makePattern "IgnoreTy" 'ignoreClass
makePattern "IntroTy" 'promotedIntroTyCon
makePattern "DerivTy" 'promotedDerivTyCon
makePattern "SimplTy" 'promotedSimplTyCon
makePattern "RuleArgTy" 'promotedRuleArgTyCon
makePattern "RuleNameTy" 'promotedRuleNameTyCon
makePattern "RuleSpecTy" 'promotedRuleSpecTyCon
makePattern "CachedTy" 'cachedClass
makePattern "CachedExpr" 'cachedVar
makePattern "TraceTy" 'traceClass

makePattern "EqPrimTy" 'eqPrimTyCon
makePattern "HEqTy" 'heqTyCon
makePattern "EqTy" 'eqTyCon
makePattern "NilTy" 'promotedNilDataCon
makePattern "ConsTy" 'promotedConsDataCon

pattern RuleUsageTy ∷ Definitions ⇒ RuleUsage → Type
pattern RuleUsageTy x ← (isRuleUsageTy → Just x)

isRuleUsageTy ∷ Definitions ⇒ Type → Maybe RuleUsage
isRuleUsageTy (IntroTy []) = Just Intro
isRuleUsageTy (DerivTy []) = Just Deriv
isRuleUsageTy (SimplTy []) = Just Simpl
isRuleUsageTy _ = Nothing

pattern NumLitTy ∷ Integer → Type
pattern NumLitTy x ← (isNumLitTy → Just x)
 where
  NumLitTy x = mkNumLitTy x

pattern StrLitTy ∷ FastString → Type
pattern StrLitTy x ← (isStrLitTy → Just x)

-- | A type-level list of rule arguments, as it appears in a @Use@ constraint.
pattern RuleArgListTy ∷ Definitions ⇒ [Type] → Type
pattern RuleArgListTy xs ← (isRuleArgListTy → Just xs)

isRuleArgListTy ∷ Definitions ⇒ Type → Maybe [Type]
isRuleArgListTy (NilTy [_]) = Just []
isRuleArgListTy (ConsTy [_, RuleArgTy [_, x], xs]) = (x :) <$> isRuleArgListTy xs
isRuleArgListTy _ = Nothing

type Cache = (?cache ∷ IORef [Type])

newCache ∷ TcPluginM (Dict Cache)
newCache = tcPluginIO do
  ref ← newIORef []
  let ?cache = ref
  pure Dict

cachedTerm ∷ (Cache, Definitions) ⇒ Type → TcPluginM EvExpr
cachedTerm t = do
  i ← tcPluginIO do
    cache ← readIORef ?cache
    case findIndex (eqType t) cache of
      Just i → pure (fromIntegral i)
      Nothing → do
        writeIORef ?cache (cache ++ [t])
        pure (fromIntegral (length cache))
  pure (CachedExpr [Type (NumLitTy i)])

type CachedSet = (Cache, ?cached ∷ [Type])

isCached ∷ CachedSet ⇒ Type → Bool
isCached t = any (eqType t) ?cached

type Messages = ?messages ∷ IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])

newMessages ∷ TcPluginM (Dict Messages)
newMessages = do
  ref ← tcPluginIO (newIORef ([], []))
  let ?messages = ref
  pure Dict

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
        | atStart loc || atStart loc' = [msg]
        | loc == loc' = [msg]
        | otherwise = [msg, msg']

      insert msg [] = [msg]
      insert msg@(_, doc) (msg'@(spn', doc') : msgs)
        | showSDoc flags doc == showSDoc flags doc' = pick msg msg' ++ msgs
        | otherwise = (spn', doc') : insert msg msgs

  (errs, warns) ← tcPluginIO (readIORef ?messages)
  traverse_ (uncurry pluginErrorAt) (undup errs)
  traverse_ (uncurry (pluginWarnAt WarningWithoutFlag)) (undup warns)

type TraceKeys = (?traceKeys ∷ [(FastString, SrcSpan)])

trace ∷ ∀ key. (KnownSymbol key, Messages, TraceKey key, TraceKeys) ⇒ SDoc → TcPluginM ()
trace doc = case lookup traceKey ?traceKeys of
  Just spn → addWarningMessageAt spn doc
  Nothing → pure ()
 where
  traceKey = fsLit (symbolVal (Proxy @key))

type Equalities = (?equalities ∷ [Coercion])

data EquivClass = EquivClass (NonEmpty (EquivInst, Coercion)) EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

repr ∷ EquivClass → Type
repr = fst . head . flatten

flatten ∷ EquivClass → NonEmpty (Type, Coercion)
flatten (EquivClass t _) = do
  (t₀, coe₀) ← t
  (t₁, coe₁) ← flattenInst t₀
  pure (t₁, mkTransCo coe₀ coe₁)

flattenInst ∷ EquivInst → NonEmpty (Type, Coercion)
flattenInst (EApp t u) = do
  (t', coet) ← flatten t
  (u', coeu) ← flatten u
  pure (mkAppTy t' u', mkAppCo coet coeu)
flattenInst (ETyCon c ts) = do
  ts' ← traverse flatten ts
  pure (mkTyConApp c (map fst ts'), mkTyConAppCo Nominal c (map snd ts'))
flattenInst (EAtomic t) = (t, mkNomReflCo t) :| []

containsCo ∷ Alternative f ⇒ EquivClass → Type → f Coercion
containsCo = matchEquiv containsCo

-- | Match an 'EquivClass' structurally against a type, using the given
-- recursive matcher for subterms.
matchEquiv ∷ Alternative f ⇒ (EquivClass → Type → f Coercion) → EquivClass → Type → f Coercion
matchEquiv rec (EquivClass ty' _) ty = asum (fmap go ty')
 where
  go (EApp t' u', coe)
    | Just (t, u) ← splitAppTy_maybe ty =
        (\coe₁ coe₂ → mkTransCo coe (mkAppCo coe₁ coe₂))
          <$> rec t' t
          <*> rec u' u
  go (ETyCon c' ts', coe)
    | Just (c, ts) ← splitTyConApp_maybe ty =
        guard (c == c' && length ts == length ts')
          *> (mkTransCo coe . mkTyConAppCo Nominal c <$> traverse (uncurry rec) (zip ts' ts))
  go (EAtomic t, coe) | eqType t ty = pure coe
  go _ = empty

sing ∷ Type → EquivClass
sing ty = EquivClass ((ty', mkNomReflCo ty) :| []) (sing (typeKind ty))
 where
  ty'
    | Just (t, u) ← splitAppTy_maybe ty = EApp (sing t) (sing u)
    | Just (c, ts) ← splitTyConApp_maybe ty = ETyCon c (map sing ts)
    | otherwise = EAtomic ty

close ∷ Coercion → EquivClass → EquivClass → EquivClass → EquivClass
close co lhs@(EquivClass lhs' _) rhs@(EquivClass rhs' _) = go
 where
  go ∷ EquivClass → EquivClass
  go c@(EquivClass (t :| ts) k) =
    EquivClass
      (first goInst t :| map (first goInst) (ts ++ lhs'' ++ rhs''))
      (go k)
   where
    clhs = c `containsCo` repr lhs
    crhs = c `containsCo` repr rhs
    lhs''
      | Just co' ← crhs
      , Nothing ← clhs =
          map (fmap (mkTransCo (mkTransCo co' (mkSymCo co)))) (toList lhs')
      | otherwise = []
    rhs''
      | Just co' ← clhs
      , Nothing ← crhs =
          map (fmap (mkTransCo (mkTransCo co' co))) (toList rhs')
      | otherwise = []

  goInst ∷ EquivInst → EquivInst
  goInst (EApp t u) = EApp (go t) (go u)
  goInst (ETyCon c ts) = ETyCon c (map go ts)
  goInst (EAtomic t) = EAtomic t

equivClass ∷ Equalities ⇒ Type → EquivClass
equivClass = go ?equalities
 where
  go [] t = sing t
  go (eq@(coercionKind → Pair lhs rhs) : eqs) t =
    close eq (go eqs lhs) (go eqs rhs) (go eqs t)

-- | Matching threads both the substitution and the kind coercion each rule
-- variable was instantiated along. The substitution stores the goal's raw type
-- for later matching, while the kind coercion records how to cast that type to
-- the rule variable's declared kind when the rule is applied.
data MatchState = MatchState
  { matchSubst ∷ Subst
  , matchCasts ∷ [(TyVar, Coercion)]
  }

-- | An initial matching state with no kind coercions recorded yet.
initMatchState ∷ Subst → MatchState
initMatchState σ = MatchState σ []

-- | The substitution with every matched type cast to its rule variable's
-- declared kind.
castedSubst ∷ MatchState → Subst
castedSubst (MatchState subst casts) = foldl' castVar subst casts
 where
  castVar σ (x, co)
    | isReflCo co = σ
    | Just t ← lookupTyVar σ x = extendTvSubstAndInScope σ x (mkCastTy t co)
    | otherwise = σ

castMatched ∷ Coercion → Type → Coercion → Coercion
castMatched kindCo t coe
  | isReflCo kindCo = coe
  | otherwise = mkTransCo coe (mkGReflRightCo Nominal t kindCo)

match ∷ Type → EquivClass → StateT MatchState [] Coercion
match template goal@(EquivClass _ goalKind) | Just x ← getTyVar_maybe template = do
  st ← get
  case lookupTyVar (matchSubst st) x of
    Just t → do
      coe ← maybe empty pure (goal `containsCo` t)
      pure case lookup x (matchCasts st) of
        Just kindCo → castMatched kindCo t coe
        Nothing → coe
    Nothing → do
      let (t, coe) = head (flatten goal)
          σ = matchSubst st
          σ' = extendTvSubstAndInScope σ x t
      put st{matchSubst = σ'}
      kindCo ← match (substTyAddInScope σ' (varType x)) goalKind
      modify \st' → st'{matchCasts = (x, kindCo) : matchCasts st'}
      pure (castMatched kindCo t coe)
match template ec = matchEquiv (flip match) ec template

matchAny ∷ [Type] → [(EquivClass, a)] → StateT MatchState [] [(a, Coercion)]
matchAny [] _ = pure []
matchAny (template : templates) goals = do
  ((goal, x), goals') ← lift (select goals)
  coe ← match template goal
  xs ← matchAny templates goals'
  pure ((x, coe) : xs)

select ∷ [a] → [(a, [a])]
select [] = []
select (x : xs) =
  (x, xs) : do
    (y, ys) ← select xs
    pure (y, x : ys)

data Rule = Rule
  { ruleDef ∷ Var
  , ruleArgs ∷ Subst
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
  -- Specified rules take precedence over default rules. Ignore constraints
  -- only suppress default rules; explicitly requested rules still apply.
  let rules =
        sortOn
          ruleUsage
          ( specifieds
              ++ filter (\rule → (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored) defaults
          )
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

  (gblEnv, _) ← getEnvs

  let annotd =
        [ (elt, name, kind)
        | elt ← globalRdrEnvElts (tcg_rdr_env gblEnv)
        , not (isLocalGRE elt)
        , let name = gre_name elt
        , kind ← nub (sort (findAnns deserializeWithData annEnv (NamedTarget name)))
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
boundedNormalise env ct = normaliseType env Nominal ct <$ checkNormalises env 1000 ct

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
        _ → []
      -- Include variable kinds so kind-only variables are also considered covered.
      covered = tyCoVarsOfTypesList (matched ++ map varType vars)
      missing = filter (`notElem` covered) vars
  unless (null missing) do
    lift . addRuleDiagnostic ruleElt spn $
      hang ("Rule" <+> quotes (ppr name) <+> "has type variables that cannot be inferred by matching the rule:") 4 (ppr missing)
    empty

checkArgs ∷ (Equalities, Messages) ⇒ SrcSpan → Subst → Type → [Var] → [Type] → MaybeT TcPluginM ()
checkArgs _ _ _ _ [] = pure ()
checkArgs spn _ t [] _ = do
  lift . addErrorMessageAt spn $
    hang "Too many arguments for use constraint:" 4 (ppr t)
  empty
checkArgs spn σ t (var : vars) (arg : args) =
  if isJust (containsCo (equivClass (typeKind arg)) (substTyAddInScope σ (varType var)))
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
  let ?traceKeys =
        mapMaybe
          ( \ct → case ctPred ct of
              TraceTy [StrLitTy key] → Just (key, ctSpan ct)
              _ → Nothing
          )
          givens

  trace @"Constraints" $
    hang (text "Givens:") 4 (ppr givens)
      $$ hang (text "Wanteds:") 4 (ppr wanteds)

  let ?equalities =
        [ ctEvCoercion (ctEvidence ct)
        | ct ← givens
        , getEqPredRole (ctPred ct) == Nominal
        , isEqPrimPred (ctPred ct)
        ]

  let pprEquality x = ppr x <+> text "∷" <+> ppr (coercionKind x)
  trace @"Equalities" (ppr (map pprEquality ?equalities))

  results ← traverse getCached givens
  let (cachedTys, givens') = partitionEithers results
  let ?cached = cachedTys
  trace @"Cached" (ppr ?cached)

  (rules, givens'') ← findRules givens'
  trace @"Rules" (ppr rules)

  applyRules evBinds givens'' wanteds rules
 where
  getCached ct = case ctPred ct of
    CachedTy [NumLitTy i] →
      Left
        <$> tcPluginIO do
          cache ← readIORef ?cache
          pure (cache !! fromIntegral i)
    _ → pure (Right ct)

data ApplyResult = ApplyResult
  { resultProgress ∷ Bool
  , resultAction ∷ TcPluginM TcPluginSolveResult
  }

applied ∷ TcPluginM TcPluginSolveResult → ApplyResult
applied = ApplyResult True

applyRules ∷ (CachedSet, Definitions, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → [Rule] → TcPluginM TcPluginSolveResult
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

applyRule ∷ (CachedSet, Definitions, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → Rule → [ApplyResult]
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
        cachedExpr ← cachedTerm goal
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
    [ applied do
        trace @"Simpl" $
          hang (text "Applying Simpl") 4 (ppr rule)
            $$ text "with"
              <+> ppr σ'
        cachedExpr ← cachedTerm goal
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
    [ ApplyResult False do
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
      (dictTc, [goal]) = splitTyConApp dictTy
      [dictDataCon] = tyConDataCons dictTc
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
       in mkTyConApp tc (fixKinds tvs tys' typeKind)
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
       in mkTyConAppCo Nominal tc (fixKinds tvs coes mkKindCo)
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

typeArgs ∷ Subst → [Var] → Maybe [Type]
typeArgs = traverse . lookupTyVar

instantiate ∷ Subst → [Var] → TcPluginM (Subst, [Type])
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
