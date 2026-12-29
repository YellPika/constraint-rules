{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}
{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures #-}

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
import Data.Either
import Data.IORef
import Data.List
import GHC.Core.TyCo.Rep
import qualified GHC.Data.Strict as Strict
import GHC.Definitions.TH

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

concat
  <$> sequence
    [ makePattern "DictTy" 'dictTyCon
    , makePattern "UseTy" 'useClass
    , makePattern "IgnoreTy" 'ignoreClass
    , makePattern "IntroTy" 'promotedIntroTyCon
    , makePattern "DerivTy" 'promotedDerivTyCon
    , makePattern "SimplTy" 'promotedSimplTyCon
    , makePattern "RuleArgTy" 'promotedRuleArgTyCon
    , makePattern "RuleNameTy" 'promotedRuleNameTyCon
    , makePattern "RuleSpecTy" 'promotedRuleSpecTyCon
    , makePattern "CachedTy" 'cachedClass
    , makePattern "CachedExpr" 'cachedVar
    , makePattern "TraceTy" 'traceClass
    , makePattern "EqPrimTy" 'eqPrimTyCon
    , makePattern "HEqTy" 'heqTyCon
    , makePattern "EqTy" 'eqTyCon
    , makePattern "NilTy" 'promotedNilDataCon
    , makePattern "ConsTy" 'promotedConsDataCon
    ]

data EquivClass = EquivClass [(EquivInst, Coercion)] EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

-- | Matching threads both the substitution and the kind coercion each rule
-- variable was instantiated along. The substitution stores the goal's raw type
-- for later matching, while the kind coercion records how to cast that type to
-- the rule variable's declared kind when the rule is applied.
data Rule = Rule
  { ruleDef ∷ Var
  , ruleState ∷ (Subst, [(TyVar, Coercion)])
  , ruleVars ∷ [Var]
  , ruleCts ∷ [Type]
  , ruleGoal ∷ RuleGoal
  , ruleLoc ∷ CtLoc
  , ruleElt ∷ Maybe GlobalRdrElt
  }

instance Outputable Rule where
  ppr Rule{..} =
    hsep
      [ ppr ruleDef
      , ppr [(var, t) | var ← ruleVars, Just t ← [lookupTyVar (fst ruleState) var]]
      , "∷"
      , "∀"
      , ppr ruleVars
      , "."
      , ppr ruleCts
      , "⇒"
      , hsep case ruleGoal of
          IntroGoal goal _ → [ppr goal, "(Intro)"]
          DerivGoal goal → [ppr goal, "(Deriv)"]
          SimplGoal lhs rhs → [ppr lhs, "~", ppr rhs, "(Simpl)"]
      ]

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

plugin ∷ Plugin
plugin =
  defaultPlugin
    { tcPlugin =
        const
          ( Just
              ( TcPlugin
                  ( (,,)
                      <$> findDefinitions
                      <*> tcPluginIO (newIORef [])
                      <*> tcPluginIO (newIORef ([], []))
                  )
                  solve
                  (const emptyUFM)
                  \(_, _, ref) → do
                    flags ← unsafeTcPluginTcM getDynFlags
                    let atStart (RealSrcSpan loc _) =
                          srcSpanStartLine loc == 1 && srcSpanStartCol loc == 1
                        atStart _ = False
                        undup =
                          foldr
                            ( \msg@(loc, doc) msgs →
                                case break ((== showSDoc flags doc) . showSDoc flags . snd) msgs of
                                  (before, msg'@(loc', _) : after) →
                                    before
                                      ++ msg
                                      : if atStart loc || atStart loc' || loc == loc'
                                        then after
                                        else msg' : after
                                  _ → msgs ++ [msg]
                            )
                            []
                        pluginDiagnostic reason =
                          TcRnUnknownMessage . UnknownDiagnostic (const NoDiagnosticOpts) . mkPlainDiagnostic reason []
                    (errs, warns) ← tcPluginIO (readIORef ref)
                    forM_ (undup errs) \(spn, doc) → unsafeTcPluginTcM (addErrAt spn (pluginDiagnostic ErrorWithoutFlag doc))
                    forM_ (undup warns) \(spn, doc) →
                      unsafeTcPluginTcM do
                        ctx ← getNamePprCtx
                        addMessages
                          (singleMessage (MsgEnvelope spn ctx (pluginDiagnostic WarningWithoutFlag doc) SevWarning (ResolvedDiagnosticReason WarningWithoutFlag)))
              )
          )
    , pluginRecompile = purePlugin
    }

solve ∷ (Dict Definitions, IORef [Type], IORef ([(SrcSpan, SDoc)], [(SrcSpan, SDoc)])) → _
solve (Dict, cacheRef, msgsRef) evBinds givens wanteds = do
  let ?cache = cacheRef
      ?messages = msgsRef
      ?traceKeys =
        [ (key, ctSpan ct)
        | ct ← givens
        , TraceTy [isStrLitTy → Just key] ← [ctPred ct]
        ]
      ?equalities =
        [ ctEvCoercion (ctEvidence ct)
        | ct ← givens
        , EqPrimTy _ ← [ctPred ct]
        ]
  trace
    "Constraints"
    ( hang (text "Givens:") 4 (ppr givens)
        $$ hang (text "Wanteds:") 4 (ppr wanteds)
    )

  trace
    "Equalities"
    (ppr [hsep [ppr x, "∷", ppr (coercionKind x)] | x ← ?equalities])

  (cachedTys, givens') ←
    partitionEithers
      <$> forM givens \ct → case ctPred ct of
        CachedTy [isNumLitTy → Just i] →
          Left
            <$> tcPluginIO ((!! fromIntegral i) <$> readIORef ?cache)
        _ → pure (Right ct)
  let ?cached = cachedTys
  trace "Cached" (ppr ?cached)

  (rules, givens'') ← do
    ignored ←
      mapMaybeM
        ( \ct → case ctPred ct of
            IgnoreTy [ruleUsageTy → Just kind, RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just var]] →
              fmap (kind,) <$> lookupName (ctSpan ct) md var
            t@(IgnoreTy _) →
              Nothing <$ addErrorMessageAt (ctSpan ct) (hang "Malformatted Ignore constraint:" 4 (ppr t))
            _ → pure Nothing
        )
        givens'
    (specifieds, remaining) ←
      partitionEithers
        <$> forM givens' \ct → case ctPred ct of
          UseTy [ruleUsageTy → Just kind, RuleSpecTy [RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just nm], goArgs → Just args]] →
            maybe (Right ct) Left
              <$> runMaybeT do
                name ← MaybeT (lookupName (ctSpan ct) md nm)
                rule ← MaybeT (makeRule Nothing kind name (ctLoc ct))
                casts ← checkArgs (ctSpan ct) emptySubst (ctPred ct) (ruleVars rule) args
                pure rule{ruleState = (mkTvSubstPrs (zip (ruleVars rule) args), casts)}
          t@(UseTy _) →
            Right ct <$ addErrorMessageAt (ctSpan ct) (malformedUse (ppr t))
          _ → pure (Right ct)
    defaults ← do
      topEnv ← getTopEnv
      annEnv ← tcPluginIO (prepareAnnotations topEnv Nothing)

      (gblEnv, _) ← getEnvs

      let annotd =
            [ (elt, name, kind)
            | elt ← globalRdrEnvElts (tcg_rdr_env gblEnv)
            , not (isLocalGRE elt)
            , let name = gre_name elt
            , kind ← nubSort (findAnns deserializeWithData annEnv (NamedTarget name))
            ]
      trace "Annotations" (ppr annotd)

      mapMaybeM
        (\(elt, name, kind) → unsafeTcPluginTcM (getCtLocM (OccurrenceOf name) Nothing) >>= makeRule (Just elt) kind name)
        annotd
    -- Specified rules take precedence over default rules. Ignore constraints
    -- only suppress default rules; explicitly requested rules still apply.
    pure
      ( sortOn
          ruleUsage
          ( specifieds
              ++ [rule | rule ← defaults, (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored]
          )
      , remaining
      )
  trace "Rules" (ppr rules)

  let loopRules [] = pure (pluginOk [] [])
      loopRules (rule@Rule{..} : remainingRules) = do
        env ← unsafeTcPluginTcM tcGetFamInstEnvs
        let (skipped, oks) =
              case ruleGoal of
                IntroGoal template goalCo →
                  let
                    -- Instantiate the template with the typed arguments and canonicalize it, so
                    -- that a goal written with a reducible type family over the rule's variables
                    -- reduces once those variables are instantiated. Without this the template
                    -- stays stuck at its declaration-site form and never matches the wanted.
                    instTemplate = substTyAddInScope (castedSubst ruleState) template
                    (template', instCo) =
                      fromMaybe
                        (instTemplate, mkNomReflCo instTemplate)
                        (boundedNormalise env instTemplate)
                    step (σ', acc) x
                      | Just t ← lookupTyVar σ' x = pure (σ', t : acc)
                      | otherwise = do
                          t ← mkTyVarTy <$> newFlexiTyVar (substTyAddInScope σ' (varType x))
                          pure (extendTvSubstAndInScope σ' x t, t : acc)
                   in
                    ( []
                    , [ do
                          (σ', ts) ← foldM step (castedSubst matchState, []) ruleVars
                          evs ← traverse (newWanted (bumpCtLocDepth (ctLoc ct)) . substTyAddInScope σ') ruleCts
                          trace "Intro" (applying "Intro" σ')

                          openEv ← caseDictExpr (Var ruleDef `mkTyApps` reverse ts `mkApps` map ctEvExpr evs) Var
                          -- The rule's evidence proves the goal as written, while the match
                          -- connects its canonical form to the wanted; chain the goal's reduction
                          -- and the instantiation's reduction in front of the match's coercion to
                          -- get from written to wanted. Each reduction is reflexive when nothing
                          -- reduces, and 'mkTransCo' then drops it, leaving the old cast.
                          pure (pluginOk [(EvExpr (mkCast openEv (mkSubCo (mkTransCo (mkTransCo (substCo σ' goalCo) instCo) (mkSymCo coe)))), ct)] (mkNonCanonical <$> evs))
                      | ct ← wanteds
                      , (coe, matchState) ← runStateT (match template' (equivClass (ctPred ct))) ruleState
                      ]
                    )
                DerivGoal _ →
                  ( []
                  , [ do
                        trace "Deriv" (applying "Deriv" (castedSubst matchState))
                        cachedExpr ← cachedTerm goal
                        openEv ← caseDictExpr ruleExpr Var
                        cachedEv ← caseDictExpr cachedExpr Var
                        emitGivensWith
                          ( case goal of
                              EqTy [_, lhs', rhs'] → rewriteClassWanted goal lhs' rhs' openEv
                              HEqTy [_, _, lhs', rhs'] → rewriteClassWanted goal lhs' rhs' openEv
                              _ → defaultRewrite
                          )
                          evBinds
                          ruleLoc
                          [openEv, cachedEv]
                          wanteds
                    | not (null wanteds)
                    , (evs, matchState) ← runStateT (matchAny ruleCts (givenGoals givens'')) ruleState
                    , args ← maybeToList (traverse (lookupTyVar (castedSubst matchState)) ruleVars)
                    , let ruleExpr = Var ruleDef `mkTyApps` args `mkApps` map castEvidence evs
                          goal = dictGoal ruleExpr
                    , not (any (eqType goal) ?cached)
                    ]
                  )
                SimplGoal lhs rhs →
                  let
                    noWanteds = null wanteds
                    lhsMatches =
                      [ (ct, child, lhsState)
                      | ct ← if noWanteds then givens'' else wanteds
                      , child ← children (ctPred ct)
                      , lhsState ← execStateT (match lhs (equivClass child)) ruleState
                      ]
                    premiseMatches = runStateT (matchAny ruleCts (givenGoals givens''))
                    (coWanteds, otherWanteds) = partition (any (isCoVarType . varType) . tyCoVarsOfTypeList . ctPred) wanteds

                    children t =
                      t
                        : concatMap
                          children
                          case t of
                            (splitAppTy_maybe → Just (t₁, t₂)) → [t₁, t₂]
                            (splitTyConApp_maybe → Just (_, ts)) → ts
                            (splitCastTy_maybe → Just (t₁, _)) → [t₁]
                            _ → []
                   in
                    ( [ addWarningMessageAt
                          (ctSpan ct)
                          ( hang
                              (hsep ["Rule", quotes (ppr ruleDef), "could not discharge its premises:"])
                              4
                              (vcat (ppr <$> (if null ps then premises else ps)))
                          )
                      | not noWanteds
                      , (ct, child, lhsState) ← lhsMatches
                      , let premises = substTyAddInScope (castedSubst lhsState) <$> ruleCts
                            ps =
                              [ p
                              | p ← premises
                              , all (null . flip runStateT lhsState . match p . fst) (givenGoals givens'')
                              ]
                      , eqType child (ctPred ct)
                      , null (premiseMatches lhsState)
                      ]
                    , [ do
                          trace "Simpl" (applying "Simpl" σ')
                          cachedExpr ← cachedTerm goal
                          cachedEv ← caseDictExpr cachedExpr Var
                          if isJust (getClassPredTys_maybe source) && noWanteds && not (eqType source target)
                            then do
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
                              coVar ← freshCo coTy
                              rewrittenExpr ← caseDictExpr ruleExpr \dict →
                                mkSingleAltCase
                                  (selExpr `mkApps` [Var dict])
                                  coVar
                                  DEFAULT
                                  []
                                  ( mkCast
                                      (ctEvExpr (ctEvidence ct))
                                      ( mkSubCo
                                          (rewriteCo lhs' (mkCoVarCo coVar) source)
                                      )
                                  )
                              ev ← newGiven evBinds (ctLoc ct) target rewrittenExpr
                              cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                              pure (pluginOk [] (mkNonCanonical <$> [ev, cachedGiven]))
                            else do
                              openEv ← caseDictExpr ruleExpr Var
                              baseResult ← emitGivensWith (rewriteClassWanted goal lhs' rhs' openEv) evBinds ruleLoc [openEv, cachedEv] otherWanteds
                              if null coWanteds
                                then pure baseResult
                                else do
                                  -- Wanted evidence that mentions a solver coercion hole cannot be
                                  -- bundled with the remaining wanteds: the hole is extracted from
                                  -- the bundle’s own result, so bundling creates a type-level cycle
                                  -- that Core Lint rejects. Solve those wanteds directly from the
                                  -- rule’s equality witness instead.
                                  coResults ← forM coWanteds \coCt → do
                                    coVar ← freshCo coTy
                                    -- The wanted's predicate may carry a kind cast on one side
                                    -- (e.g. @Foo Int ~# (Ugly Int |> Sym co@) that the rule's own
                                    -- @lhs'@/@rhs'@ do not, so the witness's type is not literally
                                    -- the wanted's. Bridge the two with a plugin-provenance
                                    -- coercion, as 'fixKindsCo' does for kind arguments. The cast
                                    -- lives in the @Case@ body, where @coVar@ is in scope.
                                    pure
                                      ( EvExpr
                                          ( mkSingleAltCase
                                              (selExpr `mkApps` [openEv])
                                              coVar
                                              DEFAULT
                                              []
                                              ( mkCast
                                                  (Var coVar)
                                                  (mkUnivCo (PluginProv "constraint-rules") Representational coTy (ctPred coCt))
                                              )
                                          )
                                      , coCt
                                      )
                                  pure (combineResults [pluginOk coResults [], baseResult])
                      | (ct, _, lhsState) ← lhsMatches
                      , (evs, matchState) ← premiseMatches lhsState
                      , let σ' = castedSubst matchState
                            ruleExpr = Var ruleDef `mkTyApps` fromMaybe [] (traverse (lookupTyVar σ') ruleVars) `mkApps` map castEvidence evs
                            goal = dictGoal ruleExpr
                            source = ctPred ct
                            lhs' = substTyAddInScope σ' lhs
                            rhs' = substTyAddInScope σ' rhs
                            -- The superclass selector that extracts the nominal equality witness from a
                            -- rule’s dictionary, instantiated at the rule’s equality types, alongside the
                            -- type of that witness. Supports both @(~)@ and @(~~)@ rule goals.
                            (selExpr, coTy) = ruleWitness goal lhs' rhs'
                            target = rewritePred lhs' rhs' source
                      , not (any (eqType goal) ?cached)
                      ]
                    )
        if null oks
          then sequence_ skipped >> (trace "Rules" (hang (text "Rule not applicable:") 4 (ppr rule)) >> loopRules remainingRules)
          else unsafeTcPluginTcM (addUsedGREs NoDeprecationWarnings (maybeToList ruleElt)) >> (combineResults <$> sequenceA oks)
       where
        applying label with =
          hang (text ("Applying " ++ label)) 4 (ppr rule)
            $$ text "with" <+> ppr with
  loopRules rules
 where
  makeRule ruleElt kind name ruleLoc = runMaybeT do
    ruleDef ←
      MaybeT
        ( unsafeTcPluginTcM (tcLookupLcl_maybe name) >>= \case
            Just ATcId{..} → pure (Just tct_id)
            _ →
              unsafeTcPluginTcM (tcLookupImported_maybe name) >>= \case
                Succeeded (AnId x) → pure (Just x)
                _ → Nothing <$ trace "Lookup" ("Could not lookup variable" <+> ppr name)
        )
    -- Uses the definition site for imported default rules, falling back to the
    -- current source location when that span is unavailable (for example, for
    -- rules from external packages). Explicit rule requests use the request site.
    spn ←
      lift
        ( if isJust ruleElt
            then
              let spn' = nameSrcSpan name
               in if isGoodSrcSpan spn' then pure spn' else unsafeTcPluginTcM getSrcSpanM
            else pure (RealSrcSpan (ctLocSpan ruleLoc) Strict.Nothing)
        )
    (ruleVars, ruleCts, goalTy) ←
      case tcSplitForAllTyVars (varType ruleDef) of
        (vars, tcSplitPhiTy → (cts, DictTy [t])) → pure (vars, cts, t)
        _ →
          reportRuleError
            ruleElt
            spn
            (malformedUse (hsep [ppr name, "∷", ppr (varType ruleDef)]))
    -- Canonicalizes an @Intro@ goal the way canonicalisation reduces a wanted, so
    -- that a goal written with a reducible type family can match an already
    -- reduced wanted, and keeps the nominal reduction coercion to cast the rule's
    -- evidence along. That coercion is reflexive when nothing reduces, and
    -- 'mkTransCo' then drops it from the cast. The reduction is bounded: a goal
    -- whose type family instances do not terminate within the step budget is
    -- treated as inert rather than hanging compilation.
    ruleGoal ← case kind of
      Intro → do
        env ← lift (unsafeTcPluginTcM tcGetFamInstEnvs)
        maybe empty (pure . uncurry IntroGoal) (boundedNormalise env goalTy)
      Deriv → pure (DerivGoal goalTy)
      Simpl → case goalTy of
        EqTy [_, lhs, rhs] → pure (SimplGoal lhs rhs)
        HEqTy [_, _, lhs, rhs] → pure (SimplGoal lhs rhs)
        _ →
          reportRuleError
            ruleElt
            spn
            (hang (hsep ["Rule", quotes (ppr name), "has invalid", ppr kind, "goal:"]) 4 (ppr goalTy))
    let missing =
          ruleVars Data.List.\\ tyCoVarsOfTypesList ((case ruleGoal of SimplGoal lhs _ → lhs : ruleCts; _ → ruleCts) ++ map varType ruleVars)
    if kind == Intro || null missing
      then pure Rule{ruleState = (emptySubst, []), ..}
      else
        reportRuleError
          ruleElt
          spn
          (hang (hsep ["Rule", quotes (ppr name), "has type variables that cannot be inferred by matching the rule:"]) 4 (ppr missing))
   where
    -- \| Malformed default rules must not break modules that merely import them.
    reportRuleError ruleElt' spn' doc =
      lift
        ( maybe
            (addErrorMessageAt spn' doc)
            ( const do
                (gblEnv, _) ← getEnvs
                addWarningMessageAt
                  spn'
                  (doc $$ (text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv)))
            )
            ruleElt'
        )
        >> empty
  ruleUsage rule = case ruleGoal rule of
    IntroGoal{} → Intro
    DerivGoal{} → Deriv
    SimplGoal{} → Simpl
  malformedUse = hang "Malformatted Use constraint:" 4
  checkArgs spn σ t vars args
    | [] ← args = pure []
    | [] ← vars =
        lift (addErrorMessageAt spn (hang "Too many arguments for use constraint:" 4 (ppr t)))
          *> empty
    | var : vars' ← vars
    , arg : args' ← args =
        case containsCo (equivClass (typeKind arg)) (substTyAddInScope σ (varType var)) of
          Just coe → ((var, coe) :) <$> checkArgs spn (extendTvSubstAndInScope σ var arg) t vars' args'
          Nothing →
            lift
              ( addErrorMessageAt
                  spn
                  ( malformedUse (ppr t)
                      $$ hang "Expected an argument of type" 4 (ppr (varType var))
                      $$ hang "but" 4 (ppr arg)
                      $$ hang "has type" 4 (ppr (typeKind arg))
                  )
              )
              *> empty
  lookupName spn mdName occ =
    findImportedModule (mkModuleNameFS mdName) NoPkgQual >>= \case
      Found _ md → Just <$> lookupOrig md (mkVarOccFS occ)
      FoundMultiple _ → bad "Found multiple modules named"
      _ → bad "Could not find a module named"
   where
    bad msg = Nothing <$ addErrorMessageAt spn (msg <+> quotes (ppr mdName))

  combineResults =
    foldr1
      (\(TcPluginSolveResult _ solved new) (TcPluginSolveResult _ solved' new') → pluginOk (solved ++ solved') (new ++ new'))

  -- \| The givens0 as goals to match rule premises against, each paired with the
  -- evidence it carries.

  cachedTerm t =
    CachedExpr . pure . Type . mkNumLitTy . fromIntegral
      <$> tcPluginIO
        do
          cache ← readIORef ?cache
          maybe (length cache <$ writeIORef ?cache (cache ++ [t])) pure (findIndex (eqType t) cache)

  -- \| Canonicalizes a type with 'normaliseType', provided a bounded structural
  -- traversal first establishes that reducing its type family applications
  -- terminates within the budget.
  boundedNormalise env t =
    (\(Reduction co t') → (t', co)) (normaliseType env Nominal t) <$ go (1000 ∷ Int) t
   where
    -- Checks that all type family applications reachable from a type reduce
    -- within the given number of steps, returning the remaining budget.
    go budget ty
      | budget < 0 = Nothing
      | Just ty' ← coreView ty = go budget ty'
      | Just (tc, tys) ← splitTyConApp_maybe ty = do
          budget' ← foldlM go budget tys
          maybe (pure budget') (go (budget' - 1) . reductionReducedType) (reduceTyFamApp_maybe env Nominal tc tys)
      | Just (f, x) ← splitAppTy_maybe ty = foldlM go budget [f, x]
      | Just (tv, body) ← splitForAllTyVar_maybe ty = foldlM go budget [varType tv, body]
      | Just (ty', _) ← splitCastTy_maybe ty = go budget ty'
      | otherwise = pure budget

  goArgs t
    | NilTy [_] ← t = Just []
    | ConsTy [_, RuleArgTy [_, x], xs] ← t = (:) x <$> goArgs xs
    | otherwise = Nothing

  ruleUsageTy t
    | IntroTy [] ← t = Just Intro
    | DerivTy [] ← t = Just Deriv
    | SimplTy [] ← t = Just Simpl
    | otherwise = Nothing

  -- The source span a constraint was made at.
  ctSpan = flip RealSrcSpan Strict.Nothing . ctLocSpan . ctLoc

  -- \| A local binder, with the argument flag the plugin always uses.
  localId = flip mkLocalId ManyTy

  newNameM occ = unsafeTcPluginTcM (newName (mkVarOcc occ))

  -- \| A wildcard local binder, with the argument flag the plugin always uses.
  givenGoals cts = [(equivClass (ctPred ct), ctEvidence ct) | ct ← cts]

  -- \| Cast evidence along the coercion its goal was reached by.
  castEvidence (ev, coe) = mkCast (ctEvExpr ev) (mkSubCo coe)

  -- \| The constraint a rule dictionary proves, which is the type argument of the
  -- dictionary's type constructor.
  dictGoal ruleExpr = goal
   where
    DictTy [goal] = exprType ruleExpr

  caseDictExpr dictExpr body = do
    dict ← (`localId` goal) <$> newNameM "dict"
    pure (mkSingleAltCase dictExpr (mkWildValBinder ManyTy (exprType dictExpr)) (DataAlt (tyConSingleDataCon dictTc)) [dict] (body dict))
   where
    (dictTc, [goal]) = splitTyConApp (exprType dictExpr)

  defaultRewrite ct =
    pure case ctPred ct of
      EqPrimTy tys → (HEqTy tys, \e → Var (classSCSelId heqClass 0) `mkTyApps` tys `mkApps` [e])
      t → (t, id)

  emitGivensWith rewrite evBinds0 loc givens0 wanteds0 =
    if null wanteds0
      then
        pluginOk [] . map mkNonCanonical <$> traverse (newGiven evBinds0 loc <$> exprType <*> id) givens0
      else do
        rewritten ← forM wanteds0 rewrite
        let (outputs, wraps) = unzip rewritten
        (output, sel) ←
          case outputs of
            [t] → pure (t, const . const)
            _ → do
              tupleCls ← tcLookupClass (cTupleTyConName (length wanteds0))
              pure
                ( mkClassPred tupleCls outputs
                , \e xs →
                    mkSingleAltCase
                      e
                      (mkWildValBinder ManyTy (exprType e))
                      (DataAlt (classDataCon tupleCls))
                      xs
                      . Var
                )

        ev ← newWanted loc (mkInvisFunTys (exprType <$> givens0) output)
        vars ← forM outputs \t → (`localId` t) <$> newNameM "x"
        let evs =
              zipWith
                (\wrap x → wrap (sel (mkApps (ctEvExpr ev) givens0) vars x))
                wraps
                vars
        trace
          "EmitGivens"
          ( hang (text "Adding") 4 (ppr ev)
              $$ hang (text "Replacing") 4 (ppr [hsep [ppr e, "∷", ppr (exprType e)] | e ← evs])
          )

        pure (pluginOk (zip (EvExpr <$> evs) wanteds0) [mkNonCanonical ev])

  freshCo ty = (`mkCoVar` ty) <$> newNameM "ruleCo"

  -- Lift a nominal equality @co ∷ lhs ~# rhs@ through the structure of @ty@,
  -- mirroring the target rewrite below: the result witnesses
  -- @ty ~# replaceType lhs rhs ty@.
  rewriteType isTarget hit miss con app = go
   where
    go ty
      | isTarget ty = hit
      | Just (tc, tys) ← splitTyConApp_maybe ty = con tc (go <$> tys)
      | Just (f, x) ← splitAppTy_maybe ty = app (go f) (go x)
      | otherwise = miss ty

  rewritePred l r =
    rewriteType
      (eqType l)
      r
      id
      (\tc → mkTyConApp tc . fixWith (\tvi tvj → extractKind tvi tvj . typeKind) (tyConTyVars tc))
      mkAppTy

  rewriteCo l hit =
    rewriteType
      (eqType l)
      hit
      mkNomReflCo
      ( \tc →
          mkTyConAppCo Nominal tc
            . fixWith
              ( \tvi tvj dependent → do
                  lhsKind ← extractKind tvi tvj (typeKind (coercionLKind dependent))
                  rhsKind ← extractKind tvi tvj (typeKind (coercionRKind dependent))
                  pure
                    ( if eqType lhsKind rhsKind
                        then mkNomReflCo lhsKind
                        else mkUnivCo (PluginProv "constraint-rules") Nominal lhsKind rhsKind
                    )
              )
              (tyConTyVars tc)
      )
      mkAppCo

  -- Fix kind arguments within a tycon’s binders while leaving any extra
  -- arguments (from an over-applied type family, say) untouched. A kind argument
  -- must follow the kind of the arguments it describes, so it is recomputed from
  -- the argument that depends on it; arguments with no dependent keep the value
  -- they were computed with. Only arguments present in @xs@ count as dependents:
  -- a partially applied constructor omits its trailing arguments, and a kind
  -- argument whose dependent is absent cannot have changed.
  fixWith f tvs xs =
    zipWith
      ( \tvi x →
          fromMaybe
            x
            ( asum
                [ f tvi (varType tvj) arg
                | (tvj, arg) ← zip tvs xs
                , tvj /= tvi
                ]
            )
      )
      tvs
      xs
      ++ drop (length tvs) xs

  -- Extract from @new@ the subkind corresponding to @tv@ in @old@.
  extractKind tv old new
    | Just tv == getTyVar_maybe old =
        Just new
    | Just (_, _, oldDom, oldRes) ← splitFunTy_maybe old
    , Just (_, _, newDom, newRes) ← splitFunTy_maybe new =
        extractKind tv oldDom newDom <|> extractKind tv oldRes newRes
    | Just (oldF, oldX) ← splitAppTy_maybe old
    , Just (newF, newX) ← splitAppTy_maybe new =
        extractKind tv oldF newF <|> extractKind tv oldX newX
    | Just (oldTc, oldTs) ← splitTyConApp_maybe old
    , Just (newTc, newTs) ← splitTyConApp_maybe new
    , oldTc == newTc
    , length oldTs == length newTs =
        asum (zipWith (extractKind tv) oldTs newTs)
    | otherwise = Nothing

  ruleWitness goal l r = (selExpr, snd (tcSplitPhiTy (exprType selExpr)))
   where
    selExpr
      | HEqTy _ ← goal = Var (classSCSelId heqClass 0) `mkTyApps` [typeKind l, typeKind r, l, r]
      | otherwise = Var (classSCSelId eqClass 0) `mkTyApps` [typeKind l, l, r]

  rewriteClassWanted goal l r openEv wanted = do
    let sourcePred = ctPred wanted
        (selExpr, coTy) = ruleWitness goal l r
        targetPred = rewritePred l r sourcePred
    if isJust (getClassPredTys_maybe sourcePred) && not (eqType sourcePred targetPred)
      then
        (targetPred,) . (\coVar e → mkSingleAltCase (selExpr `mkApps` [openEv]) coVar DEFAULT [] (mkCast e (mkSubCo (mkSymCo (rewriteCo l (mkCoVarCo coVar) sourcePred)))))
          <$> freshCo coTy
      else defaultRewrite wanted

  pluginOk = TcPluginSolveResult []

  firstRep (EquivClass ((t₀, coe₀) : _) _) =
    second (mkTransCo coe₀) case t₀ of
      EApp t u →
        case firstRep t of
          (t', coet) → bimap (mkAppTy t') (mkAppCo coet) (firstRep u)
      ETyCon c ts →
        bimap (mkTyConApp c) (mkTyConAppCo Nominal c) (unzip (firstRep <$> ts))
      EAtomic t → (t, mkNomReflCo t)

  containsCo = matchEquiv containsCo

  -- \| Match an 'EquivClass' structurally against a type, using the given
  -- recursive matcher for subterms.
  matchEquiv rec (EquivClass ty' _) ty = asum (go <$> ty')
   where
    go (inst, coe)
      | EApp t' u' ← inst
      , Just (t, u) ← splitAppTy_maybe ty =
          (mkTransCo coe .) . mkAppCo
            <$> rec t' t
            <*> rec u' u
      | ETyCon c' ts' ← inst
      , Just (c, ts) ← splitTyConApp_maybe ty
      , c == c'
      , length ts == length ts' =
          mkTransCo coe . mkTyConAppCo Nominal c <$> zipWithM rec ts' ts
      | EAtomic t ← inst
      , eqType t ty =
          pure coe
      | otherwise = empty

  {- HLINT ignore "Eta reduce" -}
  equivClass input = go ?equalities input
   where
    go [] = sing
    go (eq@(coercionKind → Pair lhs rhs) : eqs) =
      close eq (go eqs lhs) (go eqs rhs) . go eqs

    sing ty = EquivClass [(ty', mkNomReflCo ty)] (sing (typeKind ty))
     where
      ty'
        | Just (t, u) ← splitAppTy_maybe ty = EApp (sing t) (sing u)
        | Just (c, ts) ← splitTyConApp_maybe ty = ETyCon c (sing <$> ts)
        | otherwise = EAtomic ty

    close co lhs@(EquivClass lhs' _) rhs@(EquivClass rhs' _) = merge
     where
      merge c@(EquivClass (t : ts) k) =
        EquivClass
          ( first
              ( \case
                  EApp u v → EApp (merge u) (merge v)
                  ETyCon d us → ETyCon d (merge <$> us)
                  EAtomic u → EAtomic u
              )
              <$> (t : ts ++ lhs'' ++ rhs'')
          )
          (merge k)
       where
        clhs = c `containsCo` (fst . firstRep) lhs
        crhs = c `containsCo` (fst . firstRep) rhs
        lhs''
          | Just co' ← crhs
          , Nothing ← clhs =
              map (second (mkTransCo (mkTransCo co' (mkSymCo co)))) lhs'
          | otherwise = []
        rhs''
          | Just co' ← clhs
          , Nothing ← crhs =
              map (second (mkTransCo (mkTransCo co' co))) rhs'
          | otherwise = []

  -- \| The substitution with every matched type cast to its rule variable's
  -- declared kind.
  castedSubst = uncurry (foldl' castVar)
   where
    castVar σ (x, co)
      | isReflCo co = σ
      | Just t ← lookupTyVar σ x = extendTvSubstAndInScope σ x (mkCastTy t co)
      | otherwise = σ

  match template goal@(EquivClass _ goalKind) | Just x ← getTyVar_maybe template = do
    (σ, casts) ← get
    case lookupTyVar σ x of
      Just t → do
        coe ← lift (maybeToList (goal `containsCo` t))
        pure (maybe coe (mkTransCo coe . mkGReflRightCo Nominal t) (lookup x casts))
      Nothing →
        let (t, coe) = firstRep goal
            σ' = extendTvSubstAndInScope σ x t
         in do
              put (σ', casts)
              kindCo ← match (substTyAddInScope σ' (varType x)) goalKind
              modify (second ((x, kindCo) :))
              pure (mkTransCo coe (mkGReflRightCo Nominal t kindCo))
  match template ec = matchEquiv (flip match) ec template

  -- \| Matches templates against the givens without consuming them, so
  -- coinciding premises (e.g. @(C a, C a)@) can be discharged from a single
  -- given.
  matchAny templates goals =
    forM templates \template → do
      (goal, x) ← lift goals
      (x,) <$> match template goal

  addErrorMessageAt spn = tcPluginIO . modifyIORef' ?messages . first . (:) . (spn,)
  addWarningMessageAt spn = tcPluginIO . modifyIORef' ?messages . second . (:) . (spn,)

  trace key = forM_ (lookup key ?traceKeys) . flip addWarningMessageAt
