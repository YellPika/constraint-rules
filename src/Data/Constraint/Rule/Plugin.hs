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
{-# OPTIONS_GHC -Wno-partial-type-signatures -Wno-type-defaults #-}

module Data.Constraint.Rule.Plugin (plugin) where

import Data.Constraint.Rule
import Data.Constraint.Rule.Plugin.Prelude
import Data.Constraint.Rule.Plugin.Runtime
import Data.Constraint.Rule.Trace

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
import GHC.Tc.Types.Origin
import qualified GHC.Tc.Utils.Env as Env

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
    [ "DictTy" `makePattern` 'dictTyCon
    , "UseTy" `makePattern` 'useClass
    , "IgnoreTy" `makePattern` 'ignoreClass
    , "IntroTy" `makePattern` 'promotedIntroTyCon
    , "DerivTy" `makePattern` 'promotedDerivTyCon
    , "SimplTy" `makePattern` 'promotedSimplTyCon
    , "RuleArgTy" `makePattern` 'promotedRuleArgTyCon
    , "RuleNameTy" `makePattern` 'promotedRuleNameTyCon
    , "RuleSpecTy" `makePattern` 'promotedRuleSpecTyCon
    , "CachedTy" `makePattern` 'cachedClass
    , "CachedExpr" `makePattern` 'cachedVar
    , "TraceTy" `makePattern` 'traceClass
    , "EqPrimTy" `makePattern` 'eqPrimTyCon
    , "HEqTy" `makePattern` 'heqTyCon
    , "EqTy" `makePattern` 'eqTyCon
    , "NilTy" `makePattern` 'promotedNilDataCon
    , "ConsTy" `makePattern` 'promotedConsDataCon
    ]

data EquivClass = EquivClass [(EquivInst, Coercion)] EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

-- | Matching threads both the substitution and the kind coercion each rule
-- variable was instantiated along. The substitution stores the goal's raw type
-- for later matching, while the kind coercion records how to cast that type to
-- the rule variable's declared kind when the rule is applied. The visible
-- binders used to check rule arguments are recovered from the definition.
data Rule = Rule
  { ruleDef ∷ Var
  , ruleState ∷ (Subst, [(TyVar, Coercion)])
  , ruleVars ∷ [Var]
  , ruleCts ∷ [Type]
  , ruleGoal ∷ RuleGoal
  , ruleUsage ∷ RuleUsage
  , ruleLoc ∷ CtLoc
  , ruleElt ∷ Maybe GlobalRdrElt
  }

pprRule Rule{..} =
  hsep
    [ ppr ruleDef
    , ppr [(var, t) | var ← ruleVars, Just t ← [fst ruleState `lookupTyVar` var]]
    , "∷ ∀"
    , ppr ruleVars
    , "."
    , ppr ruleCts
    , "⇒"
    , hsep case ruleGoal of
        goal `IntroGoal` _ → [ppr goal, "(Intro)"]
        DerivGoal goal → [ppr goal, "(Deriv)"]
        lhs `SimplGoal` rhs → [ppr lhs, "~", ppr rhs, "(Simpl)"]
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
                    let atStart (loc `RealSrcSpan` _) =
                          srcSpanStartLine loc == 1 && srcSpanStartCol loc == 1
                        atStart _ = False
                        undup =
                          ( \m@(loc, doc) msgs →
                              case ((== flags `showSDoc` doc) . showSDoc flags . snd) `break` msgs of
                                (before, msg'@(loc', _) : after) →
                                  before
                                    ++ m
                                    : if atStart loc || atStart loc' || loc == loc'
                                      then after
                                      else msg' : after
                                _ → msgs ++ [m]
                          )
                            `foldr` []
                        pluginDiagnostic reason =
                          TcRnUnknownMessage . UnknownDiagnostic (const NoDiagnosticOpts) . mkPlainDiagnostic reason []
                    (errs, warns) ← tcPluginIO (readIORef ref)
                    undup errs `forM_` \(spn, doc) → unsafeTcPluginTcM (spn `addErrAt` (ErrorWithoutFlag `pluginDiagnostic` doc))
                    undup warns `forM_` \(spn, doc) →
                      unsafeTcPluginTcM do
                        ctx ← getNamePprCtx
                        addMessages
                          (singleMessage (MsgEnvelope spn ctx (WarningWithoutFlag `pluginDiagnostic` doc) SevWarning (ResolvedDiagnosticReason WarningWithoutFlag)))
              )
          )
    , pluginRecompile = purePlugin
    }

solve (Dict @Definitions, cacheRef, msgsRef) evBinds givens wanteds = do
  let ?equalities =
        [ ctEvCoercion (ctEvidence ct)
        | ct@(ctPred → EqPrimTy _) ← givens
        ]
  "Constraints"
    `trace` ( text "Givens:" `hang4` ppr givens
                $$ (text "Wanteds:" `hang4` ppr wanteds)
            )

  "Equalities" `trace` ppr [hsep [ppr x, "∷", ppr (coercionKind x)] | x ← ?equalities]

  -- Constraints carrying a @Cached@ marker resolve to the fact recorded
  -- at the given cache index. The index is a bound in the plugin's cache
  -- table, so an out-of-range index aborts with the underlying list-index
  -- error rather than being checked here. Retaining that behavior keeps
  -- malformed cache lookups visible instead of silently re-deriving them,
  -- so the error remains observable rather than being hidden by a
  -- re-derivation fallback.
  (cachedTys, givens') ←
    partitionEithers
      <$> givens `forM` \case
        (ctPred → CachedTy [isNumLitTy → Just i]) →
          Left
            <$> tcPluginIO ((!! fromIntegral i) <$> readIORef cacheRef)
        ct → pure (Right ct)
  "Cached" `trace` ppr cachedTys

  (rules, givens'', goals) ← do
    ignored ←
      ( \ct → case ctPred ct of
          IgnoreTy [ruleUsageTy → Just kind, RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just var]] →
            fmap (kind,) <$> (ctSpan ct `lookupName` md) var
          t@(IgnoreTy _) →
            Nothing <$ (first `addMessageAt` ctSpan ct) ("Malformatted Ignore constraint:" `hang4` ppr t)
          _ → pure Nothing
      )
        `mapMaybeM` givens'
    (specifieds, remaining) ←
      partitionEithers
        <$> givens' `forM` \ct@(ctPred → t) → case t of
          UseTy [ruleUsageTy → Just kind, RuleSpecTy [RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just nm], goArgs → Just args]] →
            Right ct `maybe` Left
              <$> runMaybeT do
                name ← MaybeT ((ctSpan ct `lookupName` md) nm)
                rule ← MaybeT (makeRule Nothing kind name (ctLoc ct))
                st ← (ctSpan ct `checkArgs` t) (binderVar <$> (not . isInferredForAllTyFlag . binderFlag) `filter` fst (tcSplitForAllTyVarBinders (varType (ruleDef rule)))) args
                pure rule{ruleState = st}
          UseTy _ →
            Right ct <$ (first `addMessageAt` ctSpan ct) ("Malformatted Use constraint:" `hang4` ppr t)
          _ → pure (Right ct)
    defaults ← do
      topEnv ← getTopEnv
      annEnv ← tcPluginIO (topEnv `prepareAnnotations` Nothing)

      (gblEnv, _) ← getEnvs

      {- HLINT ignore "Use let" -}
      annotd ←
        pure
          [ (elt, gre_name elt, kind)
          | elt ← globalRdrEnvElts (tcg_rdr_env gblEnv)
          , not (isLocalGRE elt)
          , kind ← nubSort (findAnns deserializeWithData annEnv (NamedTarget (gre_name elt)))
          ]
      "Annotations" `trace` ppr annotd

      (\(elt, name, kind) → unsafeTcPluginTcM (OccurrenceOf name `getCtLocM` Nothing) >>= (Just elt `makeRule` kind) name)
        `mapMaybeM` annotd
    -- Specified rules take precedence over default rules. Ignore constraints
    -- only suppress default rules; explicitly requested rules still apply.
    pure
      ( ruleUsage
          `sortOn` ( specifieds
                       ++ [rule | rule ← defaults, (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored]
                   )
      , remaining
      , liftA2 (,) (equivClass . ctPred) ctEvidence <$> remaining
      )
  "Rules" `trace` ppr (pprRule <$> rules)

  let loopRules [] = pure ([] `pluginOk` [])
      loopRules (rule@Rule{..} : remainingRules) = do
        env ← unsafeTcPluginTcM tcGetFamInstEnvs
        (skipped, oks) ← pure case ruleGoal of
          template `IntroGoal` goalCo →
            let
              -- Instantiate the template with the typed arguments and canonicalize it, so
              -- that a goal written with a reducible type family over the rule's variables
              -- reduces once those variables are instantiated. Without this the template
              -- stays stuck at its declaration-site form and never matches the wanted.
              instTemplate = castedSubst ruleState `substTyAddInScope` template
              (template', instCo) =
                (instTemplate, mkNomReflCo instTemplate)
                  `fromMaybe` (env `boundedNormalise` instTemplate)
              step (σ', acc) x
                | Just t ← σ' `lookupTyVar` x = pure (σ', t : acc)
                | otherwise = do
                    t ← mkTyVarTy <$> newFlexiTyVar (σ' `substTyAddInScope` varType x)
                    pure (extendTvSubstAndInScope σ' x t, t : acc)
             in
              ( []
              , [ do
                    (σ', ts) ← foldM step (castedSubst matchState, []) ruleVars
                    evs ← (newWanted (bumpCtLocDepth (ctLoc ct)) . substTyAddInScope σ') `traverse` ruleCts
                    "Intro" `applying` σ'

                    openEv ← applyDef (reverse ts) (ctEvExpr `map` evs) `caseDictExpr` Var
                    -- The rule's evidence proves the goal as written, while the match
                    -- connects its canonical form to the wanted; chain the goal's reduction
                    -- and the instantiation's reduction in front of the match's coercion to
                    -- get from written to wanted. Both reductions may mention rule variables
                    -- bound before matching, so substitute the final match substitution into
                    -- them as well. Each reduction is reflexive when nothing reduces, and
                    -- 'mkTransCo' then drops it, leaving the old cast.
                    pure ([(EvExpr (openEv `mkCast` mkSubCo (σ' `substCo` (goalCo `mkTransCo` instCo) `mkTransCo` mkSymCo coe)), ct)] `pluginOk` (mkNonCanonical <$> evs))
                | ct ← wanteds
                , (coe, matchState) ← template' `match` equivClass (ctPred ct) `runStateT` ruleState
                ]
              )
          DerivGoal _ →
            ( []
            , [ do
                  "Deriv" `applying` castedSubst matchState
                  cachedExpr ← cachedTerm goal
                  openEv ← ruleExpr `caseDictExpr` Var
                  cachedEv ← cachedExpr `caseDictExpr` Var
                  let equality = eqParts goal
                      rewriteWanted = case equality of
                        Just (lhs', rhs') → rewriteClassWanted goal lhs' rhs' openEv
                        Nothing → defaultRewrite
                  baseResult ← emitGivensWith evBinds ruleLoc [openEv, cachedEv] otherWanteds rewriteWanted
                  coResults ← maybe (pure []) (\(lhs', rhs') → solveCoWanteds goal openEv lhs' rhs' (const True)) equality
                  pure (coResults `pluginOk` [] `combineResults` baseResult)
              | not (null wanteds)
              , (evs, matchState) ← ruleCts `matchAny` goals `runStateT` ruleState
              , Just args ← [lookupTyVar (castedSubst matchState) `traverse` ruleVars]
              , let ruleExpr = applyDef args (castEvidence `map` evs)
                    DictTy [goal] = exprType ruleExpr
              , not (eqType goal `any` cachedTys)
              ]
            )
          lhs `SimplGoal` rhs →
            let
              lhsMatches =
                [ (ct, child, lhsState)
                | ct ← if null wanteds then givens'' else wanteds
                , child ← children (ctPred ct)
                , lhsState ← lhs `match` equivClass child `execStateT` ruleState
                ]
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
              ( [ (second `addMessageAt` ctSpan ct) (hsep ["Rule", quotes (ppr ruleDef), "could not discharge its premises:"] `hang4` vcat (ppr <$> if null ps then premises else ps))
                | not (null wanteds)
                , (ct, child, lhsState) ← lhsMatches
                , let premises = (castedSubst lhsState `substTyAddInScope`) <$> ruleCts
                      ps =
                        [ p
                        | p ← premises
                        , (null . (`runStateT` lhsState) . match p . fst) `all` goals
                        ]
                , child `eqType` ctPred ct
                , null (ruleCts `matchAny` goals `runStateT` lhsState)
                ]
              , [ do
                    "Simpl" `applying` σ'
                    cachedExpr ← cachedTerm added
                    cachedEv ← cachedExpr `caseDictExpr` Var
                    if direct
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
                        rewrittenExpr ←
                          ruleExpr `caseDictExpr` \dict →
                            mkSingleAltCase
                              (selExpr `mkApps` [Var dict])
                              coVar
                              DEFAULT
                              []
                              ( ctEvExpr (ctEvidence ct)
                                  `mkCast` mkSubCo
                                    ((lhs' `rewriteCo` mkCoVarCo coVar) source)
                              )
                        ev ← (evBinds `newGiven` ctLoc ct) target rewrittenExpr
                        cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                        pure ([] `pluginOk` [mkNonCanonical ev, mkNonCanonical cachedGiven])
                      else do
                        openEv ← ruleExpr `caseDictExpr` Var
                        baseResult ← emitGivensWith evBinds ruleLoc [openEv, cachedEv] otherWanteds (rewriteClassWanted goal lhs' rhs' openEv)
                        -- Wanted evidence that mentions a solver coercion hole cannot be
                        -- bundled with the remaining wanteds: the hole is extracted from
                        -- the bundle’s own result, so bundling creates a type-level cycle
                        -- that Core Lint rejects. Solve the matched wanted directly from
                        -- the rule’s equality witness instead, but only a co-wanted whose
                        -- equality this rule actually proves; any other co-wanted must be
                        -- left for GHC rather than being cast from an unrelated witness.
                        coResults ← solveCoWanteds goal openEv lhs' rhs' (source `eqType`)
                        pure (coResults `pluginOk` [] `combineResults` baseResult)
                | (ct, _, lhsState) ← lhsMatches
                , (evs, matchState) ← ruleCts `matchAny` goals `runStateT` lhsState
                , let σ' = castedSubst matchState
                      ruleExpr = applyDef ([] `fromMaybe` (lookupTyVar σ' `traverse` ruleVars)) (castEvidence `map` evs)
                      DictTy [goal] = exprType ruleExpr
                      source = ctPred ct
                      lhs' = σ' `substTyAddInScope` lhs
                      rhs' = σ' `substTyAddInScope` rhs
                      -- The superclass selector that extracts the nominal equality witness from a
                      -- rule’s dictionary, instantiated at the rule’s equality types, alongside the
                      -- type of that witness. Supports both @(~)@ and @(~~)@ rule goals.
                      (selExpr, coTy) = ruleWitness goal lhs' rhs'
                      target = rewritePred lhs' rhs' source
                      -- The direct given rewrite adds the rewritten constraint,
                      -- whereas every other path adds the rule's equality goal.
                      -- Record whichever constraint is actually added.
                      direct = isClassPred source && null wanteds && not (source `eqType` target)
                      added = if direct then target else goal
                , not (eqType added `any` cachedTys)
                ]
              )
        if null oks
          then sequence_ skipped >> "Rules" `trace` (text "Rule not applicable:" `hang4` pprRule rule) >> loopRules remainingRules
          else unsafeTcPluginTcM (NoDeprecationWarnings `addUsedGREs` maybeToList ruleElt) >> foldr1 combineResults <$> sequenceA oks
       where
        applying key with =
          key
            `trace` ( text ("Applying " ++ unpackFS key) `hang4` pprRule rule
                        $$ text "with" <+> ppr with
                    )
        applyDef args evs = Var ruleDef `mkTyApps` args `mkApps` evs
  loopRules rules
 where
  makeRule ruleElt kind name ruleLoc = runMaybeT do
    ruleDef ←
      MaybeT
        ( unsafeTcPluginTcM (Env.tcLookupLcl_maybe name) >>= \case
            Just ATcId{..} → pure (Just tct_id)
            _ →
              unsafeTcPluginTcM (tcLookupImported_maybe name) >>= \case
                Succeeded (Env.AnId x) → pure (Just x)
                _ → Nothing <$ "Lookup" `trace` ("Could not lookup variable" <+> ppr name)
        )
    -- Uses the definition site for imported default rules, falling back to the
    -- current source location when that span is unavailable (for example, for
    -- rules from external packages). Explicit rule requests use the request site.
    spn ←
      lift
        if isJust ruleElt
          then
            if isGoodSrcSpan (nameSrcSpan name)
              then pure (nameSrcSpan name)
              else unsafeTcPluginTcM getSrcSpanM
          else pure (ctLocSpan ruleLoc `RealSrcSpan` Strict.Nothing)
    (ruleVars, ruleCts, goalTy) ←
      case tcSplitForAllTyVarBinders (varType ruleDef) of
        (binders, tcSplitPhiTy → (cts, DictTy [t])) → pure (binderVars binders, cts, t)
        _ →
          reportRuleError
            ruleElt
            spn
            ("Malformatted Use constraint:" `hang4` hsep [ppr name, "∷", ppr (varType ruleDef)])
    -- Canonicalizes an @Intro@ goal the way canonicalisation reduces a wanted, so
    -- that a goal written with a reducible type family can match an already
    -- reduced wanted, and keeps the nominal reduction coercion to cast the rule's
    -- evidence along. That coercion is reflexive when nothing reduces, and
    -- 'mkTransCo' then drops it from the cast. The reduction is bounded: a goal
    -- whose type family instances do not terminate within the step budget is
    -- treated as inert rather than hanging compilation.
    ruleGoal ← case kind of
      Intro → MaybeT do
        env ← unsafeTcPluginTcM tcGetFamInstEnvs
        pure (uncurry IntroGoal <$> env `boundedNormalise` goalTy)
      Deriv → pure (DerivGoal goalTy)
      Simpl →
        maybe
          ( reportRuleError
              ruleElt
              spn
              (hsep ["Rule", quotes (ppr name), "has invalid", ppr kind, "goal:"] `hang4` ppr goalTy)
          )
          (pure . uncurry SimplGoal)
          (eqParts goalTy)
    let missing =
          ruleVars Data.List.\\ tyCoVarsOfTypesList ((case ruleGoal of lhs `SimplGoal` _ → lhs : ruleCts; _ → ruleCts) ++ varType `map` ruleVars)
    if kind == Intro || null missing
      then pure Rule{ruleUsage = kind, ruleState = (emptySubst, []), ..}
      else
        reportRuleError
          ruleElt
          spn
          (hsep ["Rule", quotes (ppr name), "has type variables that cannot be inferred by matching the rule:"] `hang4` ppr missing)
   where
    -- \| Malformed default rules must not break modules that merely import them.
    reportRuleError ruleElt' spn' doc =
      lift
        ( maybe
            (addMessageAt first spn' doc)
            ( const do
                (gblEnv, _) ← getEnvs
                addMessageAt
                  second
                  spn'
                  (doc $$ text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv))
            )
            ruleElt'
        )
        >> mzero
  hang4 = (`hang` 4)
  checkArgs spn t vars args = go (emptySubst, []) vars args
   where
    bad doc = lift (addMessageAt first spn doc) *> mzero
    go st _ [] = pure st
    go _ [] _ = bad ("Too many arguments for use constraint:" `hang4` ppr t)
    go (σ, casts) (var : vars') (arg : args') =
      case argEquiv `containsCo` effectiveKind of
        Just coe → step σ casts coe
        Nothing
          | (σ', casts', coe) : _ ←
              [ (σ', casts', coe)
              | (_, (σ', casts')) ← effectiveKind `match` argEquiv `runStateT` (σ, casts)
              , Just coe ← [argEquiv `containsCo` (castedSubst (σ', casts') `substTyAddInScope` varType var)]
              ] →
              step σ' casts' coe
          | otherwise →
              bad
                ( "Malformatted Use constraint:" `hang4` ppr t
                    $$ ("Expected an argument of type" `hang4` ppr (varType var))
                    $$ ("but" `hang4` ppr arg)
                    $$ ("has type" `hang4` ppr (typeKind arg))
                )
     where
      argEquiv = equivClass (typeKind arg)
      effectiveKind = castedSubst (σ, casts) `substTyAddInScope` varType var
      step σ' casts' coe = go (extendTvSubstAndInScope σ' var arg, (var, coe) : casts') vars' args'
  lookupName spn mdName occ =
    mkModuleNameFS mdName `findImportedModule` NoPkgQual >>= \case
      _ `Found` md → Just <$> md `lookupOrig` mkVarOccFS occ
      FoundMultiple _ → bad "Found multiple modules named"
      _ → bad "Could not find a module named"
   where
    bad m = Nothing <$ addMessageAt first spn (m <+> quotes (ppr mdName))

  combineResults (TcPluginSolveResult _ solved new) (TcPluginSolveResult _ solved' new') =
    (solved ++ solved') `pluginOk` (new ++ new')

  -- \| The givens0 as goals to match rule premises against, each paired with the
  -- evidence it carries.

  cachedTerm t =
    CachedExpr . pure . Type . mkNumLitTy . fromIntegral
      <$> tcPluginIO
        do
          cache ← readIORef cacheRef
          maybe (length cache <$ cacheRef `writeIORef` (cache ++ [t])) pure (eqType t `findIndex` cache)

  -- \| Canonicalizes a type with 'normaliseType', provided a bounded structural
  -- traversal first establishes that reducing its type family applications
  -- terminates within the budget.
  boundedNormalise env t =
    (liftA2 (,) reductionReducedType reductionCoercion $! normaliseType env Nominal t) <$ 1000 `go` t
   where
    -- Checks that all type family applications reachable from a type reduce
    -- within the given number of steps, returning the remaining budget. Every
    -- visited node consumes budget, so structural traversal is bounded too and
    -- a family that duplicates its argument cannot grow an unbounded traversal.
    go budget ty
      | budget <= 0 = Nothing
      | Just ty' ← coreView ty = budget' `go` ty'
      | Just (tc, tys) ← splitTyConApp_maybe ty = do
          budget'' ← foldlM go budget' tys
          maybe (pure budget'') (go (pred budget'') . reductionReducedType) (reduceTyFamApp_maybe env Nominal tc tys)
      | Just (f, x) ← splitAppTy_maybe ty = foldlM go budget' [f, x]
      | Just (tv, body) ← splitForAllTyVar_maybe ty = foldlM go budget' [varType tv, body]
      | Just (ty', _) ← splitCastTy_maybe ty = budget' `go` ty'
      | otherwise = pure budget'
     where
      budget' = pred budget

  goArgs = \case
    NilTy [_] → Just []
    ConsTy [_, RuleArgTy [_, x], xs] → (:) x <$> goArgs xs
    _ → Nothing

  eqParts = \case
    EqTy [_, l, r] → Just (l, r)
    HEqTy [_, _, l, r] → Just (l, r)
    _ → Nothing

  ruleUsageTy = \case
    IntroTy [] → Just Intro
    DerivTy [] → Just Deriv
    SimplTy [] → Just Simpl
    _ → Nothing

  -- The source span a constraint was made at.
  ctSpan = (`RealSrcSpan` Strict.Nothing) . ctLocSpan . ctLoc

  newNameM = unsafeTcPluginTcM . newName . mkVarOcc

  (coWanteds, otherWanteds) = (any (isCoVarType . varType) . tyCoVarsOfTypeList . ctPred) `partition` wanteds

  solveCoWanteds goal openEv lhs' rhs' allowed =
    [ coCt
    | coCt@(ctPred → p@(EqPrimTy _)) ← coWanteds
    , allowed p
    , EqPrimTy [_, _, l, r] ← [rewritePred lhs' rhs' p]
    , l `eqTypeUpToCasts` r
    ]
      `forM` coEvidence goal lhs' rhs' openEv

  -- The wanted's predicate may carry a kind cast on one side
  -- (e.g. @Foo Int ~# (Ugly Int |> Sym co@) that the rule's own
  -- @lhs'@/@rhs'@ do not, so the witness's type is not literally
  -- the wanted's. Bridge the two with a plugin-provenance
  -- coercion, as 'fixKindsCo' does for kind arguments. The cast
  -- lives in the @Case@ body, where @coVar@ is in scope.
  coEvidence goal lhs' rhs' openEv coCt = do
    coVar ← freshCo coTy
    pure
      ( EvExpr
          ( mkSingleAltCase
              (selExpr `mkApps` [openEv])
              coVar
              DEFAULT
              []
              (Var coVar `mkCast` (PluginProv "constraint-rules" `mkUnivCo` Representational) coTy (ctPred coCt))
          )
      , coCt
      )
   where
    (selExpr, coTy) = ruleWitness goal lhs' rhs'

  freshCo ty = (`mkCoVar` ty) <$> newNameM "ruleCo"

  -- \| Cast evidence along the coercion its goal was reached by.
  castEvidence (ev, coe) = ctEvExpr ev `mkCast` mkSubCo coe

  caseDictExpr dictExpr body = do
    dict ← (`mkLocalId` ManyTy) `flip` goal <$> newNameM "dict"
    pure (mkSingleAltCase dictExpr (ManyTy `mkWildValBinder` exprType dictExpr) (DataAlt (tyConSingleDataCon dictTc)) [dict] (body dict))
   where
    (dictTc, [goal]) = splitTyConApp (exprType dictExpr)

  defaultRewrite (ctPred → EqPrimTy tys) =
    pure (HEqTy tys, (scSel heqClass `mkTyApps` tys `mkApps`) . pure)
  defaultRewrite ct = pure (ctPred ct, id)

  emitGivensWith evBinds0 loc givens0 wanteds0 rewrite =
    if null wanteds0
      then
        pluginOk [] . map mkNonCanonical <$> (evBinds0 `newGiven` loc <$> exprType <*> id) `traverse` givens0
      else do
        (outputs, wraps) ← rewrite `mapAndUnzipM` wanteds0
        (output, sel) ←
          case outputs of
            [t] → pure (t, const . const)
            _ → do
              tupleCls ← tcLookupClass (cTupleTyConName (length wanteds0))
              pure
                ( tupleCls `mkClassPred` outputs
                , \e →
                    (. Var)
                      . mkSingleAltCase
                        e
                        (ManyTy `mkWildValBinder` exprType e)
                        (DataAlt (classDataCon tupleCls))
                )

        ev ← loc `newWanted` ((exprType <$> givens0) `mkInvisFunTys` output)
        vars ← outputs `forM` \t → (`mkLocalId` ManyTy) `flip` t <$> newNameM "x"
        let evs =
              zipWith
                (. sel (ctEvExpr ev `mkApps` givens0) vars)
                wraps
                vars
        "EmitGivens"
          `trace` ( text "Adding" `hang4` ppr ev
                      $$ (text "Replacing" `hang4` ppr [hsep [ppr e, "∷", ppr (exprType e)] | e ← evs])
                  )

        pure ((EvExpr <$> evs) `zip` wanteds0 `pluginOk` [mkNonCanonical ev])

  -- Lift a nominal equality @co ∷ lhs ~# rhs@ through the structure of @ty@,
  -- mirroring the target rewrite below: the result witnesses
  -- @ty ~# replaceType lhs rhs ty@.
  rewriteType miss app con cast applyTail target hit = go
   where
    -- Aggressive rewrites may change the kind of a casted subterm. If that
    -- makes the enclosing constructor ill-kinded (some dependents still have
    -- the old kind), retry with the conservative rewrite, which leaves such
    -- casts alone, so unrelated arguments can still be rewritten.
    go = goWith True
    goSafe = goWith False
    goWith aggressive ty
      | target `eqType` ty = hit
      | Just (inner, kco) ← splitCastTy_maybe ty =
          cast aggressive ty inner kco (goWith aggressive inner)
      | Just (tc, tys) ← splitTyConApp_maybe ty =
          prefix (goWith aggressive) tc tys
            `orElse` con ty tc (goWith aggressive <$> tys) (goSafe <$> tys)
      | Just (f, x) ← splitAppTy_maybe ty = goWith aggressive f `app` goWith aggressive x
      | otherwise = miss ty
    prefix rec tc tys =
      listToMaybe
        [ result
        | k ← reverse [0 .. length tys - 1]
        , target `eqType` mkTyConApp tc (take k tys)
        , Just result ← [applyTail rec hit (drop k tys)]
        ]

  -- Compare two types ignoring kind casts introduced by GHC.
  eqTypeUpToCasts l r
    | Just (l', _) ← splitCastTy_maybe l = l' `eqTypeUpToCasts` r
    | Just (r', _) ← splitCastTy_maybe r = l `eqTypeUpToCasts` r'
    | Just (f, x) ← splitAppTy_maybe l
    , Just (f', x') ← splitAppTy_maybe r =
        f `eqTypeUpToCasts` f' && x `eqTypeUpToCasts` x'
    | Just (tc, ts) ← splitTyConApp_maybe l
    , Just (tc', ts') ← splitTyConApp_maybe r
    , tc == tc'
    , ts `equalLength` ts' =
        and (zipWith eqTypeUpToCasts ts ts')
    | otherwise = l `eqType` r

  -- Replace every occurrence of one kind by another in a rewritten kind.
  replaceKind old new = go
   where
    go ty
      | old `eqType` ty = new
      | Just (inner, kco) ← splitCastTy_maybe ty = go inner `mkCastTy` kco
      | Just (tc, tys) ← splitTyConApp_maybe ty = mkTyConApp tc (go <$> tys)
      | Just (f, x) ← splitAppTy_maybe ty = mkAppTy (go f) (go x)
      | otherwise = ty

  -- The kind cast to use after a kind-changing inner rewrite: the outer kind
  -- follows the inner kind through the same replacement.
  castKind orig inner inner' =
    let oldKind = typeKind inner
        newKind = typeKind inner'
        newOuter = replaceKind oldKind newKind (typeKind orig)
     in if oldKind `eqType` newKind
          then Nothing
          else Just ((PluginProv "constraint-rules" `mkUnivCo` Nominal) newKind newOuter)

  rewritePred target hit =
    rewriteType
      id
      mkAppTy
      ( \orig tc tys safeTys →
          (orig `maybe` mkTyConApp tc)
            ( fixWith eqType id (tyConTyVars tc) tys (((. typeKind) .) . extractKind)
                `mplus` fixWith eqType id (tyConTyVars tc) safeTys (((. typeKind) .) . extractKind)
            )
      )
      ( \aggressive orig inner kco inner' →
          if inner' `eqType` inner
            then orig
            else
              if typeKind inner' `eqType` typeKind inner
                then inner' `mkCastTy` kco
                else
                  if aggressive
                    then case castKind orig inner inner' of
                      Just kco' → inner' `mkCastTy` kco'
                      Nothing → orig
                    else orig
      )
      applyTail
      target
      hit
   where
    applyTail go = foldM \t x → do
      let x' = go x
      (_, _, dom, _) ← splitFunTy_maybe (typeKind t)
      guard (typeKind x' `eqType` dom)
      pure (mkAppTy t x')

  rewriteCo target hit =
    rewriteType
      mkNomReflCo
      mkAppCo
      ( \orig tc coes safeCoes →
          maybe
            (mkNomReflCo orig)
            (Nominal `mkTyConAppCo` tc)
            (fixCoes tc coes `mplus` fixCoes tc safeCoes)
      )
      ( \aggressive orig inner kco innerCo@(coercionRKind → inner') →
          if inner' `eqType` inner
            then mkNomReflCo orig
            else
              if typeKind inner' `eqType` typeKind inner
                then
                  mkSymCo (mkGReflRightCo Nominal inner kco)
                    `mkTransCo` innerCo
                    `mkTransCo` mkGReflRightCo Nominal inner' kco
                else
                  if aggressive
                    then case castKind orig inner inner' of
                      Just kco' →
                        mkSymCo (mkGReflRightCo Nominal inner kco)
                          `mkTransCo` innerCo
                          `mkTransCo` mkGReflRightCo Nominal inner' kco'
                      Nothing → mkNomReflCo orig
                    else mkNomReflCo orig
      )
      applyTail
      target
      hit
   where
    fixCoes tc coes =
      fixWith
        ( \c d →
            coercionLKind c `eqType` coercionLKind d
              && coercionRKind c `eqType` coercionRKind d
        )
        coercionRKind
        (tyConTyVars tc)
        coes
        \tvi old dependent → do
          lhsKind ← extractKind tvi old (typeKind (coercionLKind dependent))
          rhsKind ← extractKind tvi old (typeKind (coercionRKind dependent))
          pure
            if lhsKind `eqType` rhsKind
              then mkNomReflCo lhsKind
              else (PluginProv "constraint-rules" `mkUnivCo` Nominal) lhsKind rhsKind
    applyTail go = foldM \co x → do
      let xCo = go x
      (_, _, domL, _) ← splitFunTy_maybe (typeKind (coercionLKind co))
      (_, _, domR, _) ← splitFunTy_maybe (typeKind (coercionRKind co))
      guard (typeKind (coercionLKind xCo) `eqType` domL)
      guard (typeKind (coercionRKind xCo) `eqType` domR)
      pure (mkAppCo co xCo)

  -- Fix kind arguments within a tycon’s binders while leaving any extra
  -- arguments (from an over-applied type family, say) untouched. A kind argument
  -- must follow the kind of the arguments it describes, so it is recomputed from
  -- them; arguments with no dependent keep the value they were computed with.
  -- Only arguments present in @xs@ count as dependents: a partially applied
  -- constructor omits its trailing arguments, and a kind argument whose dependent
  -- is absent cannot have changed. All dependents of a kind binder must agree on
  -- the recomputed value: if they disagree (a shared kind parameter whose
  -- arguments are rewritten to different kinds), no well-kinded rewrite exists,
  -- so the whole constructor application is left unchanged ('Nothing' here,
  -- which the callers turn into the original type or a reflexive coercion).
  -- Each rewritten argument must also have the kind its binder declares once
  -- any recomputed kind arguments are substituted into it; otherwise the
  -- argument has no well-kinded result and the application is left unchanged.
  fixWith eq argType tvs xs f = do
    ys ←
      (++ length tvs `drop` xs)
        <$> tvs `zip` xs `forM` \(tvi, x) →
          case catMaybes [(tvi `f` varType tvj) arg | (tvj, arg) ← tvs `zip` xs, tvj /= tvi] of
            [] → Just x
            c : cs → if eq c `all` cs then Just c else Nothing
    if and
      [ typeKind ak `eqType` substTyWith tvs (argType <$> ys) (varType tv)
      | (tv, argType → ak) ← tvs `zip` ys
      ]
      then Just ys
      else Nothing

  -- Extract from @new@ the subkind corresponding to @tv@ in @old@.
  extractKind tv = go
   where
    go old new
      | Just tv == getTyVar_maybe old =
          Just new
      | Just (_, _, oldDom, oldRes) ← splitFunTy_maybe old
      , Just (_, _, newDom, newRes) ← splitFunTy_maybe new =
          oldDom `go` newDom `mplus` go oldRes newRes
      | Just (oldF, oldX) ← splitAppTy_maybe old
      , Just (newF, newX) ← splitAppTy_maybe new =
          oldF `go` newF `mplus` go oldX newX
      | Just (oldTc, oldTs) ← splitTyConApp_maybe old
      , Just (newTc, newTs) ← splitTyConApp_maybe new
      , oldTc == newTc
      , oldTs `equalLength` newTs =
          msum (zipWith go oldTs newTs)
      | otherwise = Nothing

  ruleWitness goal l r = (selExpr, snd (tcSplitPhiTy (exprType selExpr)))
   where
    selExpr
      | HEqTy _ ← goal = scSel heqClass `mkTyApps` [typeKind l, typeKind r, l, r]
      | otherwise = scSel eqClass `mkTyApps` [typeKind l, l, r]

  rewriteClassWanted goal l r openEv wanted
    | sourcePred `eqType` target = defaultRewrite wanted
    | isClassPred sourcePred = do
        coVar ← freshCo coTy
        pure
          ( target
          , mkSingleAltCase (selExpr `mkApps` [openEv]) coVar DEFAULT []
              . (`mkCast` mkSubCo (mkSymCo ((l `rewriteCo` mkCoVarCo coVar) sourcePred)))
          )
    | EqPrimTy targetTys ← target = do
        coVar ← freshCo coTy
        pure
          ( HEqTy targetTys
          , \e →
              mkSingleAltCase
                (selExpr `mkApps` [openEv])
                coVar
                DEFAULT
                []
                ( (scSel heqClass `mkTyApps` targetTys `mkApps` [e])
                    `mkCast` mkSubCo (mkSymCo ((l `rewriteCo` mkCoVarCo coVar) sourcePred))
                )
          )
    | otherwise = defaultRewrite wanted
   where
    sourcePred = ctPred wanted
    target = rewritePred l r sourcePred
    (selExpr, coTy) = ruleWitness goal l r

  pluginOk = TcPluginSolveResult []

  scSel = Var . (`classSCSelId` 0)

  firstRep (((t₀, coe₀) : _) `EquivClass` _) =
    mkTransCo coe₀ `second` case t₀ of
      t `EApp` u →
        case firstRep t of
          (t', coet) → (mkAppTy t' `bimap` mkAppCo coet) (firstRep u)
      c `ETyCon` ts →
        (mkTyConApp c `bimap` (Nominal `mkTyConAppCo` c)) (unzip (firstRep <$> ts))
      EAtomic t → (t, mkNomReflCo t)

  containsCo = matchEquiv containsCo

  -- \| Match an 'EquivClass' structurally against a type, using the given
  -- recursive matcher for subterms.
  matchEquiv rec (ty' `EquivClass` _) ty = msum (go <$> ty')
   where
    go (inst, coe)
      | t' `EApp` u' ← inst
      , Just (t, u) ← splitAppTy_maybe ty =
          fmap (mkTransCo coe) (mkAppCo <$> t' `rec` t <*> u' `rec` u)
      | c' `ETyCon` ts' ← inst
      , Just (c, ts) ← splitTyConApp_maybe ty
      , c == c'
      , ts `equalLength` ts' =
          mkTransCo coe . (Nominal `mkTyConAppCo` c) <$> zipWithM rec ts' ts
      | EAtomic t ← inst
      , t `eqType` ty =
          pure coe
      | otherwise = mzero

  {- HLINT ignore "Eta reduce" -}
  equivClass input = ?equalities `go` input
   where
    go [] = sing
    go (eq@(coercionKind → lhs `Pair` rhs) : eqs) =
      close eq (eqs `go` lhs) (eqs `go` rhs) . go eqs

    sing ty = [(ty', mkNomReflCo ty)] `EquivClass` sing (typeKind ty)
     where
      ty'
        | Just (t, u) ← splitAppTy_maybe ty = sing t `EApp` sing u
        | Just (c, ts) ← splitTyConApp_maybe ty = c `ETyCon` (sing <$> ts)
        | otherwise = EAtomic ty

    close co lhs@(lhs' `EquivClass` _) rhs@(rhs' `EquivClass` _) = merge
     where
      merge c@((t : ts) `EquivClass` k) =
        EquivClass
          ( first
              ( \case
                  u `EApp` v → merge u `EApp` merge v
                  d `ETyCon` us → d `ETyCon` (merge <$> us)
                  e → e
              )
              <$> t
                : ts
                ++ [mkTransCo (co' `mkTransCo` mkSymCo co) `second` x | isNothing clhs, co' ← maybeToList crhs, x ← lhs']
                ++ [mkTransCo (co' `mkTransCo` co) `second` x | isNothing crhs, co' ← maybeToList clhs, x ← rhs']
          )
          (merge k)
       where
        clhs = c `containsCo` (fst . firstRep) lhs
        crhs = c `containsCo` (fst . firstRep) rhs

  -- \| The substitution with every matched type cast to its rule variable's
  -- declared kind.
  castedSubst = uncurry (foldl' castVar)
   where
    castVar σ (x, co)
      | isReflCo co = σ
      | Just t ← σ `lookupTyVar` x = extendTvSubstAndInScope σ x (t `mkCastTy` co)
      | otherwise = σ

  match (getTyVar_maybe → Just x) goal@(_ `EquivClass` goalKind) = do
    (σ, casts) ← get
    case σ `lookupTyVar` x of
      Just t → do
        Just coe ← lift [goal `containsCo` t]
        pure (maybe coe (mkTransCo coe . mkGReflRightCo Nominal t) (x `lookup` casts))
      Nothing → do
        let (t, coe) = firstRep goal
            σ' = extendTvSubstAndInScope σ x t
        put (σ', casts)
        kindCo ← σ' `substTyAddInScope` varType x `match` goalKind
        modify (second ((x, kindCo) :))
        pure (coe `mkTransCo` mkGReflRightCo Nominal t kindCo)
  match template ec = (flip match `matchEquiv` ec) template

  -- \| Matches templates against the givens without consuming them, so
  -- coinciding premises (e.g. @(C a, C a)@) can be discharged from a single
  -- given.
  matchAny templates goals =
    templates `forM` \template → do
      (goal, x) ← lift goals
      (x,) <$> template `match` goal

  addMessageAt f spn doc = tcPluginIO (modifyIORef' msgsRef (f ((spn, doc) :)))

  trace key =
    forM_
      (key `lookup` [(key', ctSpan ct) | ct@(ctPred → TraceTy [isStrLitTy → Just key']) ← givens])
      . flip (addMessageAt second)
