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
import qualified Data.Functor as Functor
import Data.IORef
import Data.List (find, findIndex, nub, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), head, toList)
import Data.Proxy
import GHC.Core.TyCo.Rep (UnivCoProvenance (PluginProv))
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

cachedTerm ∷ (Cache, Definitions) ⇒ Type → TcPluginM EvExpr
cachedTerm t =
  CachedExpr . (: []) . Type . NumLitTy . fromIntegral
    <$> tcPluginIO
      do
        cache ← readIORef ?cache
        case findIndex (eqType t) cache of
          Just i → pure i
          Nothing → length cache <$ writeIORef ?cache (cache ++ [t])

type CachedSet = (Cache, ?cached ∷ [Type])

isCached ∷ CachedSet ⇒ Type → Bool
isCached t = any (eqType t) ?cached

type Messages = ?messages ∷ IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])

addErrorMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addErrorMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (first ((spn, doc) :)))

addWarningMessageAt ∷ Messages ⇒ SrcSpan → SDoc → TcPluginM ()
addWarningMessageAt spn doc =
  tcPluginIO (modifyIORef' ?messages (second ((spn, doc) :)))

type TraceKeys = (?traceKeys ∷ [(FastString, SrcSpan)])

trace ∷ ∀ key. (KnownSymbol key, Messages, TraceKey key, TraceKeys) ⇒ SDoc → TcPluginM ()
trace doc = traverse_ (`addWarningMessageAt` doc) (lookup (fsLit (symbolVal (Proxy @key))) ?traceKeys)

type Equalities = (?equalities ∷ [Coercion])

data EquivClass = EquivClass (NonEmpty (EquivInst, Coercion)) EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

flatten ∷ EquivClass → NonEmpty (Type, Coercion)
flatten (EquivClass reps _) =
  reps >>= \(t₀, coe₀) → second (mkTransCo coe₀) <$> go t₀
 where
  go (EApp t u) = do
    (t', coet) ← flatten t
    bimap (mkAppTy t') (mkAppCo coet) <$> flatten u
  go (ETyCon c ts) =
    bimap (mkTyConApp c) (mkTyConAppCo Nominal c) . Functor.unzip <$> traverse flatten ts
  go (EAtomic t) = (t, mkNomReflCo t) :| []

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
    | Just (c, ts) ← splitTyConApp_maybe ty
    , c == c'
    , length ts == length ts' =
        mkTransCo coe . mkTyConAppCo Nominal c <$> traverse (uncurry rec) (zip ts' ts)
  go (EAtomic t, coe) | eqType t ty = pure coe
  go _ = empty

equivClass ∷ Equalities ⇒ Type → EquivClass
equivClass = go ?equalities
 where
  go [] t = sing t
  go (eq@(coercionKind → Pair lhs rhs) : eqs) t =
    close eq (go eqs lhs) (go eqs rhs) (go eqs t)

  repr = fst . head . flatten

  sing ty = EquivClass ((ty', mkNomReflCo ty) :| []) (sing (typeKind ty))
   where
    ty'
      | Just (t, u) ← splitAppTy_maybe ty = EApp (sing t) (sing u)
      | Just (c, ts) ← splitTyConApp_maybe ty = ETyCon c (map sing ts)
      | otherwise = EAtomic ty

  close co lhs@(EquivClass lhs' _) rhs@(EquivClass rhs' _) = merge
   where
    merge c@(EquivClass (t :| ts) k) =
      EquivClass
        (first mergeInst t :| map (first mergeInst) (ts ++ lhs'' ++ rhs''))
        (merge k)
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

    mergeInst (EApp t u) = EApp (merge t) (merge u)
    mergeInst (ETyCon c ts) = ETyCon c (map merge ts)
    mergeInst (EAtomic t) = EAtomic t

-- | Matching threads both the substitution and the kind coercion each rule
-- variable was instantiated along. The substitution stores the goal's raw type
-- for later matching, while the kind coercion records how to cast that type to
-- the rule variable's declared kind when the rule is applied.
data MatchState = MatchState
  { matchSubst ∷ Subst
  , matchCasts ∷ [(TyVar, Coercion)]
  }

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
      state \st' → (castMatched kindCo t coe, st'{matchCasts = (x, kindCo) : matchCasts st'})
match template ec = matchEquiv (flip match) ec template

matchAny ∷ [Type] → [(EquivClass, a)] → StateT MatchState [] [(a, Coercion)]
matchAny [] _ = pure []
matchAny (template : templates) goals = do
  ((goal, x), goals') ← lift (select goals)
  coe ← match template goal
  ((x, coe) :) <$> matchAny templates goals'
 where
  -- Premises draw from the givens without consuming them, so coinciding
  -- premises (e.g. @(C a, C a)@) can be discharged from a single given.
  select [] = []
  select xs = [(x, xs) | x ← xs]

data Rule = Rule
  { ruleDef ∷ Var
  , ruleArgs ∷ Subst
  , ruleCasts ∷ [(TyVar, Coercion)]
  , ruleVars ∷ [Var]
  , ruleCts ∷ [Type]
  , ruleGoal ∷ RuleGoal
  , ruleLoc ∷ CtLoc
  , ruleElt ∷ Maybe GlobalRdrElt
  }

instance Outputable Rule where
  ppr Rule{..} =
    ppr ruleDef
      <+> ppr [(var, t) | var ← ruleVars, Just t ← [lookupTyVar ruleArgs var]]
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
  pure
    ( sortOn
        ruleUsage
        ( specifieds
            ++ filter (\rule → (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored) defaults
        )
    , givens'
    )

findIgnored ∷ (Definitions, Equalities, Messages) ⇒ [Ct] → TcPluginM [(RuleUsage, Name)]
findIgnored = mapMaybeM \ct → go (ctSpan ct) (ctPred ct)
 where
  go spn (IgnoreTy [RuleUsageTy kind, RuleNameTy [StrLitTy md, StrLitTy var]]) =
    fmap (kind,) <$> lookupName spn md var
  go spn t@(IgnoreTy _) =
    Nothing <$ addErrorMessageAt spn (hang "Malformatted Ignore constraint:" 4 (ppr t))
  go _ _ = pure Nothing

findSpecifiedRules ∷ (Definitions, Equalities, Messages, TraceKeys) ⇒ [Ct] → TcPluginM ([Rule], [Ct])
findSpecifiedRules cts =
  partitionEithers
    <$> traverse (\ct → maybe (Right ct) Left <$> go ct) cts
 where
  go ct@(ctPred → t@(UseTy [RuleUsageTy kind, RuleSpecTy [RuleNameTy [StrLitTy md, StrLitTy nm], RuleArgListTy args]])) = runMaybeT do
    name ← MaybeT (lookupName (ctSpan ct) md nm)
    rule ← MaybeT (makeRule Nothing (ctLoc ct) kind name)
    let vars = ruleVars rule
    casts ← checkArgs (ctSpan ct) emptySubst t vars args
    pure rule{ruleArgs = mkTvSubstPrs (zip vars args), ruleCasts = casts}
  go ct@(ctPred → t@(UseTy _)) =
    Nothing <$ addErrorMessageAt (ctSpan ct) (hang "Malformatted Use constraint:" 4 (ppr t))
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
  ruleGoal ← parseRuleGoal ruleElt spn name kind goalTy
  checkRuleVars ruleElt spn name kind ruleVars ruleCts ruleGoal
  pure Rule{ruleArgs = emptySubst, ruleCasts = [], ..}
 where
  -- Uses the definition site for imported default rules, falling back to the
  -- current source location when that span is unavailable (for example, for
  -- rules from external packages). Explicit rule requests use the request site.
  ruleSpan (Just _) _ name'
    | isGoodSrcSpan spn' = pure spn'
    | otherwise = unsafeTcPluginTcM getSrcSpanM
   where
    spn' = nameSrcSpan name'
  ruleSpan Nothing loc _ = pure (srcSpanOf loc)

  lookupVar nm = do
    local ← unsafeTcPluginTcM (tcLookupLcl_maybe nm)
    case local of
      Just ATcId{..} → pure (Just tct_id)
      _ → do
        global ← unsafeTcPluginTcM (tcLookupImported_maybe nm)
        case global of
          Succeeded (AnId x) → pure (Just x)
          _ → Nothing <$ trace @"Lookup" ("Could not lookup variable" <+> ppr nm)

-- | Malformed default rules must not break modules that merely import them.
reportRuleError ∷ Messages ⇒ Maybe GlobalRdrElt → SrcSpan → SDoc → MaybeT TcPluginM a
reportRuleError ruleElt spn doc = do
  lift $ case ruleElt of
    Just _ → do
      (gblEnv, _) ← getEnvs
      addWarningMessageAt spn $
        doc $$ (text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv))
    Nothing → addErrorMessageAt spn doc
  empty

parseRuleType ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → Type → MaybeT TcPluginM ([Var], [Type], Type)
parseRuleType _ _ _ (tcSplitForAllTyVars → (vars, tcSplitPhiTy → (cts, DictTy [t]))) = pure (vars, cts, t)
parseRuleType ruleElt spn name t =
  reportRuleError ruleElt spn $
    hang "Malformatted Use constraint:" 4 (ppr name <+> "∷" <+> ppr t)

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
parseRuleGoal ruleElt spn name kind goal =
  reportRuleError ruleElt spn $
    hang ("Rule" <+> quotes (ppr name) <+> "has invalid" <+> ppr kind <+> "goal:") 4 (ppr goal)

-- | Canonicalizes a type with 'normaliseType', provided a bounded structural
-- traversal first establishes that reducing its type family applications
-- terminates within the budget.
boundedNormalise ∷ FamInstEnvs → Type → Maybe Reduction
boundedNormalise env ty = normaliseType env Nominal ty <$ checkNormalises env (1000 ∷ Int) ty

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
  | Just (f, x) ← splitAppTy_maybe ty = foldlM (checkNormalises env) budget [f, x]
  | Just (_, mult, arg, res) ← splitFunTy_maybe ty = foldlM (checkNormalises env) budget [mult, arg, res]
  | Just (tv, body) ← splitForAllTyVar_maybe ty = foldlM (checkNormalises env) budget [varType tv, body]
  | Just (ty', _) ← splitCastTy_maybe ty = checkNormalises env budget ty'
  | otherwise = pure budget

-- | Ensures that every quantified variable of a derivation or simplification
-- rule can be determined by matching the rule.
checkRuleVars ∷ (Definitions, Messages) ⇒ Maybe GlobalRdrElt → SrcSpan → Name → RuleUsage → [Var] → [Type] → RuleGoal → MaybeT TcPluginM ()
checkRuleVars _ _ _ Intro _ _ _ = pure ()
checkRuleVars ruleElt spn name _ vars cts goal = do
  let
    -- Include variable kinds so kind-only variables are also considered covered.
    missing =
      filter
        (`notElem` tyCoVarsOfTypesList ((case goal of SimplGoal lhs _ → lhs : cts; _ → cts) ++ map varType vars))
        vars
  unless (null missing)
    $ reportRuleError ruleElt spn
    $ hang ("Rule" <+> quotes (ppr name) <+> "has type variables that cannot be inferred by matching the rule:") 4 (ppr missing)

checkArgs ∷ (Equalities, Messages) ⇒ SrcSpan → Subst → Type → [Var] → [Type] → MaybeT TcPluginM [(TyVar, Coercion)]
checkArgs _ _ _ _ [] = pure []
checkArgs spn _ t [] _ =
  ( lift . addErrorMessageAt spn $
      hang "Too many arguments for use constraint:" 4 (ppr t)
  )
    *> empty
checkArgs spn σ t (var : vars) (arg : args) =
  case containsCo (equivClass (typeKind arg)) (substTyAddInScope σ (varType var)) of
    Just coe → ((var, coe) :) <$> checkArgs spn (extendTvSubstAndInScope σ var arg) t vars args
    Nothing →
      ( lift . addErrorMessageAt spn $
          hang "Malformatted Use constraint:" 4 (ppr t)
            $$ hang "Expected an argument of type" 4 (ppr (varType var))
            $$ hang "but" 4 (ppr arg)
            $$ hang "has type" 4 (ppr (typeKind arg))
      )
        *> empty

lookupName ∷ Messages ⇒ SrcSpan → FastString → FastString → TcPluginM (Maybe Name)
lookupName spn mdName occ = do
  result ← findImportedModule (mkModuleNameFS mdName) NoPkgQual
  case result of
    Found _ md → Just <$> lookupOrig md (mkVarOccFS occ)
    FoundMultiple _ →
      Nothing <$ addErrorMessageAt spn ("Found multiple modules named" <+> quotes (ppr mdName))
    _ →
      Nothing <$ addErrorMessageAt spn ("Could not find a module named" <+> quotes (ppr mdName))

plugin ∷ Plugin
plugin =
  defaultPlugin
    { tcPlugin =
        const
          ( Just
              TcPlugin
                { tcPluginInit =
                    (,,)
                      <$> findDefinitions
                      <*> tcPluginIO (newIORef [])
                      <*> tcPluginIO (newIORef ([], []))
                , tcPluginSolve = solve
                , tcPluginRewrite = const emptyUFM
                , tcPluginStop = \(_, _, msgs) → reportMessages msgs
                }
          )
    , pluginRecompile = purePlugin
    }
 where
  reportMessages ref = do
    flags ← unsafeTcPluginTcM getDynFlags
    let undup = foldr insert []
        atStart (srcSpanStart → RealSrcLoc loc _) =
          srcLocLine loc == 1 && srcLocCol loc == 1
        atStart _ = False
        insert msg@(loc, doc) msgs =
          case break ((== showSDoc flags doc) . showSDoc flags . snd) msgs of
            (before, msg'@(loc', _) : after)
              | not (atStart loc || atStart loc' || loc == loc') → before ++ msg : msg' : after
              | otherwise → before ++ msg : after
            _ → msgs ++ [msg]
    (errs, warns) ← tcPluginIO (readIORef ref)
    traverse_ (uncurry pluginErrorAt) (undup errs)
    traverse_ (uncurry pluginWarnAt) (undup warns)

solve ∷ (Dict Definitions, IORef [Type], IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])) → EvBindsVar → [Ct] → [Ct] → TcPluginM TcPluginSolveResult
solve (Dict, cacheRef, msgsRef) evBinds givens wanteds = do
  let ?cache = cacheRef
      ?messages = msgsRef
      ?traceKeys =
        [ (key, ctSpan ct)
        | ct ← givens
        , TraceTy [StrLitTy key] ← [ctPred ct]
        ]

  trace @"Constraints" $
    hang (text "Givens:") 4 (ppr givens)
      $$ hang (text "Wanteds:") 4 (ppr wanteds)

  let ?equalities =
        [ ctEvCoercion (ctEvidence ct)
        | ct ← givens
        , getEqPredRole (ctPred ct) == Nominal
        , isEqPrimPred (ctPred ct)
        ]

  trace @"Equalities" $
    ppr (map (\x → ppr x <+> text "∷" <+> ppr (coercionKind x)) ?equalities)

  (cachedTys, givens') ←
    partitionEithers
      <$> traverse
        ( \ct → case ctPred ct of
            CachedTy [NumLitTy i] →
              Left
                <$> tcPluginIO ((!! fromIntegral i) <$> readIORef ?cache)
            _ → pure (Right ct)
        )
        givens
  let ?cached = cachedTys
  trace @"Cached" (ppr ?cached)

  (rules, givens'') ← findRules givens'
  trace @"Rules" (ppr rules)

  applyRules evBinds givens'' wanteds rules

type ApplyResult = (Bool, TcPluginM TcPluginSolveResult)

applyRules ∷ (CachedSet, Definitions, Equalities, Messages, TraceKeys) ⇒ EvBindsVar → [Ct] → [Ct] → [Rule] → TcPluginM TcPluginSolveResult
applyRules evBinds givens wanteds = go
 where
  go [] = pure (pluginOk [] [])
  go (rule : rules) = do
    env ← unsafeTcPluginTcM tcGetFamInstEnvs
    let results = applyRule env evBinds givens wanteds rule
    case filter fst results of
      [] → do
        traverse_ snd results
        trace @"Rules" (hang (text "Rule not applicable:") 4 (ppr rule))
        go rules
      oks@(_ : _) → do
        unsafeTcPluginTcM (addUsedGREs NoDeprecationWarnings (maybeToList (ruleElt rule)))
        combineResults <$> traverse snd oks

-- | Merge the results of several successful applications of one rule into a
-- single solve result, concatenating the constraints each solved and emitted.
-- A rule can rewrite more than one given in a single pass (e.g. two distinct
-- givens sharing one equality premise); keeping only the first application
-- would leave the other givens unrevised. No result here is ever insoluble,
-- so that field is simply reset.
combineResults ∷ [TcPluginSolveResult] → TcPluginSolveResult
combineResults [] = pluginOk [] []
combineResults (r : rs) = case r of
  TcPluginSolveResult _ solved new → case combineResults rs of
    TcPluginSolveResult _ solved' new' → pluginOk (solved ++ solved') (new ++ new')

-- | The givens as goals to match rule premises against, each paired with the
-- evidence it carries.
givenGoals ∷ Equalities ⇒ [Ct] → [(EquivClass, CtEvidence)]
givenGoals = map ((,) <$> equivClass . ctPred <*> ctEvidence)

-- | Cast evidence along the coercion its goal was reached by.
castEvidence ∷ (CtEvidence, Coercion) → CoreExpr
castEvidence (ev, coe) = mkCast (ctEvExpr ev) (mkSubCo coe)

applyRule ∷ (CachedSet, Definitions, Equalities, Messages, TraceKeys) ⇒ FamInstEnvs → EvBindsVar → [Ct] → [Ct] → Rule → [ApplyResult]
applyRule env _ _ wanteds rule@Rule{ruleGoal = IntroGoal template goalCo, ..} = do
  ct ← wanteds
  -- Instantiate the template with the typed arguments and canonicalize it, so
  -- that a goal written with a reducible type family over the rule's variables
  -- reduces once those variables are instantiated. Without this the template
  -- stays stuck at its declaration-site form and never matches the wanted.
  let instTemplate = substTyAddInScope (castedSubst (MatchState ruleArgs ruleCasts)) template
      (template', instCo) = case boundedNormalise env instTemplate of
        Just (Reduction co t) → (t, co)
        Nothing → (instTemplate, mkNomReflCo instTemplate)
  (coe, matchState) ← runStateT (match template' (equivClass (ctPred ct))) (MatchState ruleArgs ruleCasts)
  pure
    ( (True,) do
        (σ', args) ← instantiate (castedSubst matchState) ruleVars
        evs ← traverse (newWanted (bumpCtLocDepth (ctLoc ct)) . substTyAddInScope σ') ruleCts
        trace @"Intro" $
          hang (text "Applying Intro") 4 (ppr rule)
            $$ text "with"
              <+> ppr σ'

        openEv ← caseDictExpr (mkRuleExpr ruleDef args (map ctEvExpr evs)) Var
        -- The rule's evidence proves the goal as written, while the match
        -- connects its canonical form to the wanted; chain the goal's reduction
        -- and the instantiation's reduction in front of the match's coercion to
        -- get from written to wanted. Each reduction is reflexive when nothing
        -- reduces, and 'mkTransCo' then drops it, leaving the old cast.
        pure (pluginOk [(EvExpr (mkCast openEv (mkSubCo (mkTransCo (mkTransCo (substCo σ' goalCo) instCo) (mkSymCo coe)))), ct)] (map mkNonCanonical evs))
    )
 where
  instantiate σ vars = do
    (σ', ts) ← foldM step (σ, []) vars
    pure (σ', reverse ts)
   where
    step (σ', acc) x
      | Just t ← lookupTyVar σ' x = pure (σ', t : acc)
      | otherwise = do
          t ← mkTyVarTy <$> newFlexiTyVar (substTyAddInScope σ' (varType x))
          pure (extendTvSubstAndInScope σ' x t, t : acc)
applyRule _env evBinds givens wanteds rule@Rule{ruleGoal = DerivGoal _, ..} = do
  guard (not (null wanteds))
  (evs, matchState) ← runStateT (matchAny ruleCts (givenGoals givens)) (MatchState ruleArgs ruleCasts)
  args ← maybeToList (typeArgs (castedSubst matchState) ruleVars)
  let ruleExpr = mkRuleExpr ruleDef args (map castEvidence evs)
      goal = dictGoal ruleExpr
  guard (not (isCached goal))
  pure
    ( (True,) do
        trace @"Deriv" $
          hang (text "Applying Deriv") 4 (ppr rule)
            $$ text "with"
              <+> ppr (castedSubst matchState)
        cachedExpr ← cachedTerm goal
        openEv ← caseDictExpr ruleExpr Var
        cachedEv ← caseDictExpr cachedExpr Var
        emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
    )
applyRule _env evBinds givens wanteds rule@Rule{ruleGoal = SimplGoal lhs rhs, ..} =
  successes ++ failures
 where
  noWanteds = null wanteds
  cts = if noWanteds then givens else wanteds
  lhsMatches =
    [ (ct, child, lhsState)
    | ct ← cts
    , child ← children (ctPred ct)
    , lhsState ← execStateT (match lhs (equivClass child)) (MatchState ruleArgs ruleCasts)
    ]
  premiseMatches = runStateT (matchAny ruleCts (givenGoals givens))
  successes =
    [ (True,) do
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
                        (mkSubCo (liftType (mkCoVarCo coVar) lhs' source))
                rewrittenExpr ← caseDictExpr ruleExpr \dict →
                  Case (selExpr `mkApps` [Var dict]) coVar target [Alt DEFAULT [] castExpr]
                ev ← newGiven evBinds (ctLoc ct) target rewrittenExpr
                cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                pure (pluginOk [] (map mkNonCanonical [ev, cachedGiven]))
          _ → do
            openEv ← caseDictExpr ruleExpr Var
            let coWanteds = filter mentionsCoercionVar wanteds
                otherWanteds = filter (not . mentionsCoercionVar) wanteds
            baseResult ← emitGivens evBinds ruleLoc [openEv, cachedEv] otherWanteds
            case coWanteds of
              [] → pure baseResult
              _ → do
                -- Wanted evidence that mentions a solver coercion hole cannot be
                -- bundled with the remaining wanteds: the hole is extracted from
                -- the bundle’s own result, so bundling creates a type-level cycle
                -- that Core Lint rejects. Solve those wanteds directly from the
                -- rule’s equality witness instead.
                Just (selExpr, coTy) ← pure (ruleWitness goal lhs' rhs')
                coResults ← forM coWanteds \coCt → do
                  coName ← unsafeTcPluginTcM (newName (mkVarOcc "ruleCo"))
                  let coVar = mkCoVar coName coTy
                      -- The wanted's predicate may carry a kind cast on one side
                      -- (e.g. @Foo Int ~# (Ugly Int |> Sym co@) that the rule's own
                      -- @lhs'@/@rhs'@ do not, so the witness's type is not literally
                      -- the wanted's. Bridge the two with a plugin-provenance
                      -- coercion, as 'kindCoOf' does for kind arguments. The cast
                      -- lives in the @Case@ body, where @coVar@ is in scope.
                      castCo = mkUnivCo (PluginProv "constraint-rules") Representational coTy (ctPred coCt)
                      coExpr = Case (selExpr `mkApps` [openEv]) coVar (ctPred coCt) [Alt DEFAULT [] (mkCast (Var coVar) castCo)]
                  pure (EvExpr coExpr, coCt)
                pure (combineResults [pluginOk coResults [], baseResult])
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
    [ (False,) do
        let premises = map (substTyAddInScope (castedSubst lhsState)) ruleCts
            ps = filter (\p → all (\(ec, _) → null (runStateT (match p ec) lhsState)) (givenGoals givens)) premises
        addWarningMessageAt (ctSpan ct) $
          hang
            (text "Rule" <+> quotes (ppr ruleDef) <+> text "could not discharge its premises:")
            4
            (vcat (map ppr (if null ps then premises else ps)))
        pure (pluginOk [] [])
    | not noWanteds
    , (ct, child, lhsState) ← lhsMatches
    , eqType child (ctPred ct)
    , null (premiseMatches lhsState)
    ]

  replaceType l r =
    rewriteType
      (eqType l)
      r
      id
      (\tc tys → mkTyConApp tc (fixKinds (tyConTyVars tc) tys typeKind (Just kindDom)))
      mkAppTy

  -- The superclass selector that extracts the nominal equality witness from a
  -- rule’s dictionary, instantiated at the rule’s equality types, alongside the
  -- type of that witness. Supports both @(~)@ and @(~~)@ rule goals.
  ruleWitness goal l r = case goal of
    HEqTy _ → Just (mkSel (classSCSelId heqClass 0) [typeKind l, typeKind r, l, r])
    EqTy _ → Just (mkSel (classSCSelId eqClass 0) [typeKind l, l, r])
    _ → Nothing
   where
    -- Instantiate a selector at the given types, returning it alongside the
    -- type of the witness it computes.
    mkSel sel tys =
      (\selExpr → (selExpr, snd (tcSplitPhiTy (exprType selExpr)))) (Var sel `mkTyApps` tys)

  -- Lift a nominal equality @co ∷ lhs ~# rhs@ through the structure of @ty@,
  -- mirroring 'replaceType': the result witnesses @ty ~# replaceType lhs rhs ty@.
  liftType co l =
    rewriteType
      (eqType l)
      co
      mkNomReflCo
      (\tc coes → mkTyConAppCo Nominal tc (fixKinds (tyConTyVars tc) coes kindCoOf Nothing))
      mkAppCo

  rewriteType isTarget hit miss con app = go
   where
    go ty
      | isTarget ty = hit
      | Just (tc, tys) ← splitTyConApp_maybe ty = con tc (map go tys)
      | Just (f, x) ← splitAppTy_maybe ty = app (go f) (go x)
      | otherwise = miss ty

  -- Fix kind arguments within a tycon’s binders while leaving any extra
  -- arguments (from an over-applied type family, say) untouched. A kind argument
  -- must follow the kind of the arguments it describes, so @kindOf@ recomputes
  -- it from the argument that depends on it; arguments with no dependent keep
  -- the value they were computed with. Only arguments present in @xs@ count as
  -- dependents: a partially applied constructor omits its trailing arguments, and
  -- a kind argument whose dependent is absent cannot have changed.
  --
  -- @proj@ post-processes the recomputed value, and is only needed on the type
  -- side: @typeKind@ yields the whole kind (@k -> Type@), whose domain is the
  -- kind argument, whereas @mkKindCo@ already yields the kind coercion itself.
  -- Dependency *detection* is independent of @proj@, since a dependent’s kind is
  -- the same question whichever side is asking.
  fixKinds tvs xs kindOf proj = zipWith3 f [0 ..] tvs prefix ++ rest
   where
    (prefix, rest) = splitAt (length tvs) xs
    f i tvi x =
      maybe x (recompute tvi) $
        find
          (\(j, tvj) → j /= i && kindDependsOn tvj (mkTyVarTy tvi))
          (zip [0 ..] (take (length xs) tvs))
    recompute tvi (j, tvj)
      | eqType (varType tvj) (mkTyVarTy tvi) = kindOf (xs !! j)
      | Just p ← proj = p (kindOf (xs !! j))
      | otherwise = kindOf (xs !! j)
    kindDependsOn tvj kv =
      eqType (varType tvj) kv
        || case splitFunTy_maybe (varType tvj) of
          Just (_, _, dom, _) → eqType dom kv
          Nothing → False

  children t =
    t : case t of
      (splitAppTy_maybe → Just (t₁, t₂)) → concatMap children [t₁, t₂]
      (splitTyConApp_maybe → Just (_, ts)) → concatMap children ts
      (splitFunTy_maybe → Just (_, _, t₁, t₂)) → concatMap children [t₁, t₂]
      (splitCastTy_maybe → Just (t₁, _)) → children t₁
      _ → []

-- | The domain of a function kind, or the kind itself if it is not a function
-- kind. Used to recompute a kind argument whose dependent binder ranges over a
-- function kind (e.g. @f ∷ k → Type@ fixes the kind argument to @k@).
kindDom ∷ Type → Type
kindDom ty = case splitFunTy_maybe ty of
  Just (_, _, dom, _) → dom
  Nothing → ty

-- | Fabricate the coercion for a tycon's kind-argument slot. @dependent@ is the
-- coercion standing in for the dependent argument; its ends' kinds are function
-- kinds whose domains are the kind arguments on each side (@f ∷ k → Type@ pins
-- @k@). Those domains are generally unequal, and no proof relates them, so the
-- slot is filled with a plugin-provenance 'UnivCo' rather than a real equality.
kindCoOf ∷ Coercion → Coercion
kindCoOf dependent
  | eqType lhsKindArg rhsKindArg = mkKindCo dependent
  | otherwise = mkUnivCo (PluginProv "constraint-rules") Nominal lhsKindArg rhsKindArg
 where
  lhsKindArg = kindDom (typeKind (coercionLKind dependent))
  rhsKindArg = kindDom (typeKind (coercionRKind dependent))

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
  let (dictTc, [goal]) = splitTyConApp (exprType dictExpr)
      [dictDataCon] = tyConDataCons dictTc
  dict ← (`localId` goal) <$> unsafeTcPluginTcM (newName (mkVarOcc "dict"))
  pure
    ( mkSingleAltCase
        dictExpr
        (valBinder (exprType dictExpr))
        (DataAlt dictDataCon)
        [dict]
        (body dict)
    )

typeArgs ∷ Subst → [Var] → Maybe [Type]
typeArgs = traverse . lookupTyVar

-- | Does the constraint’s predicate mention a coercion-typed variable? Used to
-- detect wanteds whose evidence depends on a solver-generated coercion hole.
mentionsCoercionVar ∷ Ct → Bool
mentionsCoercionVar ct = any (isCoVarType . varType) (tyCoVarsOfTypesList [ctPred ct])

emitGivens ∷ (Messages, TraceKeys) ⇒ EvBindsVar → CtLoc → [EvExpr] → [Ct] → TcPluginM TcPluginSolveResult
emitGivens evBinds loc givens [] =
  pluginOk [] . map mkNonCanonical <$> traverse (newGiven evBinds loc <$> exprType <*> id) givens
emitGivens _ loc givens wanteds = do
  let remap (EqPrimTy tys) = HEqTy tys
      remap t = t
      unmap (EqPrimTy tys) e = Var (classSCSelId heqClass 0) `mkTyApps` tys `mkApps` [e]
      unmap _ e = e
      outputs = map (remap . ctPred) wanteds
  (output, sel) ←
    case outputs of
      [t] → pure (t, const . const)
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
  let evs = zipWith (\ct x → unmap (ctPred ct) (sel (mkApps (ctEvExpr ev) givens) vars x)) wanteds vars
  trace @"EmitGivens" $
    hang (text "Adding") 4 (ppr ev)
      $$ hang (text "Replacing") 4 (ppr (map (\e → ppr e <+> text "∷" <+> ppr (exprType e)) evs))

  pure (pluginOk (zip (map EvExpr evs) wanteds) [mkNonCanonical ev])

pluginOk ∷ [(EvTerm, Ct)] → [Ct] → TcPluginSolveResult
pluginOk = TcPluginSolveResult []
