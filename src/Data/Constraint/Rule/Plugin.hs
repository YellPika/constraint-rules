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

import Control.Applicative (liftA3)
import Control.Arrow ((&&&), (***))
import Control.Monad
import Control.Monad.Trans.Class
import Control.Monad.Trans.State
import Data.Bifunctor
import Data.Constraint hiding ((&&&), (***))
import Data.Either
import Data.Function (on)
import Data.Functor ((<&>))
import Data.IORef
import Data.List
import Data.Monoid (Any (..))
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
                  (liftA3 (,,) findDefinitions (tcPluginIO (newIORef [])) (tcPluginIO (newIORef ([], []))))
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
            Nothing <$ atFirst (ctSpan ct) ("Malformatted Ignore constraint:" `hang4` ppr t)
          _ → pure Nothing
      )
        `mapMaybeM` givens'
    (specifieds, remaining) ←
      partitionEithers
        <$> sequence
          [ case t of
              UseTy [ruleUsageTy → Just kind, RuleSpecTy [RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just nm], goArgs → Just args]] →
                Right ct `maybe` Left
                  <$> runMaybeT do
                    name ← MaybeT ((spn `lookupName` md) nm)
                    rule ← MaybeT (makeRule Nothing kind name (ctLoc ct))
                    st ← (spn `checkArgs` t) (binderVar <$> (not . isInferredForAllTyFlag . binderFlag) `filter` fst (tcSplitForAllTyVarBinders (varType (ruleDef rule)))) args
                    pure rule{ruleState = st}
              UseTy _ →
                Right ct <$ atFirst spn ("Malformatted Use constraint:" `hang4` ppr t)
              _ → pure (Right ct)
          | ct@(ctPred → t) ← givens'
          , let spn = ctSpan ct
          ]
    defaults ← do
      topEnv ← getTopEnv
      annEnv ← tcPluginIO (topEnv `prepareAnnotations` Nothing)

      (gblEnv, _) ← getEnvs

      let annotd =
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
      , (equivClass . ctPred &&& ctEvidence) <$> remaining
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
                  openEv ← ruleExpr `caseDictExpr` Var
                  cachedEv ← cachedDict goal
                  let equality = eqParts goal
                      rewriteWanted = maybe defaultRewrite (uncurry (rewriteClassWanted goal openEv)) equality
                  baseResult ← emitGivensWith evBinds ruleLoc [openEv, cachedEv] otherWanteds rewriteWanted
                  coResults ← maybe (pure []) (uncurry (solveCoWanteds goal openEv (const True))) equality
                  pure (coResults `pluginOk` [] `combineResults` baseResult)
              | not noWanteds
              , (evs, matchState) ← matchCts ruleState
              , Just args ← [lookupTyVar (castedSubst matchState) `traverse` ruleVars]
              , let ruleExpr = applyDef args (castEvidence `map` evs)
                    DictTy [goal] = exprType ruleExpr
              , not (eqType goal `any` cachedTys)
              ]
            )
          lhs `SimplGoal` rhs →
            let
              lhsMatches =
                [ (ct, source, child, lhsState)
                | ct@(ctPred → source) ← if noWanteds then givens'' else wanteds
                , child ← children source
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
                | not noWanteds
                , (ct, source, child, lhsState) ← lhsMatches
                , let premises = (castedSubst lhsState `substTyAddInScope`) <$> ruleCts
                      ps =
                        [ p
                        | p ← premises
                        , (null . (`runStateT` lhsState) . match p . fst) `all` goals
                        ]
                , child `eqType` source
                , null (matchCts lhsState)
                ]
              , [ do
                    "Simpl" `applying` σ'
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
                        let co = (lhs' `rewriteCo` mkCoVarCo coVar) source
                        -- Only add the rewritten given when the lifted coercion
                        -- actually reaches the rewritten predicate; otherwise the
                        -- rewriter fell back to reflexivity and the given is left
                        -- unchanged.
                        if coercionLKind co `eqType` source
                          && coercionRKind co `eqType` target
                          then do
                            cachedEv ← cachedDict added
                            rewrittenExpr ←
                              ruleExpr `caseDictExpr` \dict →
                                mkSingleAltCase
                                  (selExpr `mkApps` [Var dict])
                                  coVar
                                  DEFAULT
                                  []
                                  ( ctEvExpr (ctEvidence ct)
                                      `mkCast` mkSubCo co
                                  )
                            ev ← (evBinds `newGiven` ctLoc ct) target rewrittenExpr
                            cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                            pure ([] `pluginOk` [mkNonCanonical ev, mkNonCanonical cachedGiven])
                          else pure ([] `pluginOk` [])
                      else do
                        cachedEv ← cachedDict added
                        openEv ← ruleExpr `caseDictExpr` Var
                        baseResult ← emitGivensWith evBinds ruleLoc [openEv, cachedEv] otherWanteds (rewriteClassWanted goal openEv lhs' rhs')
                        -- Wanted evidence that mentions a solver coercion hole cannot be
                        -- bundled with the remaining wanteds: the hole is extracted from
                        -- the bundle’s own result, so bundling creates a type-level cycle
                        -- that Core Lint rejects. Solve the matched wanted directly from
                        -- the rule’s equality witness instead, but only a co-wanted whose
                        -- equality this rule actually proves; any other co-wanted must be
                        -- left for GHC rather than being cast from an unrelated witness.
                        coResults ← solveCoWanteds goal openEv (source `eqType`) lhs' rhs'
                        pure (coResults `pluginOk` [] `combineResults` baseResult)
                | (ct, source, _, lhsState) ← lhsMatches
                , (evs, matchState) ← matchCts lhsState
                , let σ' = castedSubst matchState
                      ruleExpr = applyDef ([] `fromMaybe` (lookupTyVar σ' `traverse` ruleVars)) (castEvidence `map` evs)
                      DictTy [goal] = exprType ruleExpr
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
                      direct =
                        isClassPred source
                          && noWanteds
                          && not (source `eqType` target)
                          && sameKind target source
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
        matchCts =
          runStateT
            ( ruleCts `forM` \template → do
                (goal, x) ← lift goals
                (x,) <$> template `match` goal
            )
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
    let reportRuleError' doc =
          lift
            ( maybe
                (atFirst spn doc)
                ( const do
                    (gblEnv, _) ← getEnvs
                    addMessageAt
                      second
                      spn
                      (doc $$ text "Ignoring this default rule while compiling" <+> ppr (tcg_mod gblEnv))
                )
                ruleElt
            )
            >> mzero
    (ruleVars, ruleCts, goalTy) ←
      case tcSplitForAllTyVarBinders (varType ruleDef) of
        (binders, tcSplitPhiTy → (cts, DictTy [t])) → pure (binderVars binders, cts, t)
        _ →
          reportRuleError' ("Malformatted Use constraint:" `hang4` hsep [ppr name, "∷", ppr (varType ruleDef)])
    -- Canonicalizes an @Intro@ goal the way canonicalisation reduces a wanted, so
    -- that a goal written with a reducible type family can match an already
    -- reduced wanted, and keeps the nominal reduction coercion to cast the rule's
    -- evidence along. That coercion is reflexive when nothing reduces, and
    -- 'mkTransCo' then drops it from the cast. The reduction is bounded: a goal
    -- whose type family instances do not terminate within the step budget is
    -- treated as inert rather than hanging compilation.
    ruleGoal ← case kind of
      Intro →
        MaybeT
          ( unsafeTcPluginTcM tcGetFamInstEnvs
              <&> (uncurry IntroGoal <$>)
                . (`boundedNormalise` goalTy)
          )
      Deriv → pure (DerivGoal goalTy)
      Simpl →
        maybe
          ( reportRuleError'
              (hsep ["Rule", quotes (ppr name), "has invalid", ppr kind, "goal:"] `hang4` ppr goalTy)
          )
          (pure . uncurry SimplGoal)
          (eqParts goalTy)
    let missing =
          ruleVars Data.List.\\ tyCoVarsOfTypesList ((case ruleGoal of lhs `SimplGoal` _ → lhs : ruleCts; _ → ruleCts) ++ varType `map` ruleVars)
    if kind == Intro || null missing
      then pure Rule{ruleUsage = kind, ruleState = (emptySubst, []), ..}
      else
        reportRuleError'
          (hsep ["Rule", quotes (ppr name), "has type variables that cannot be inferred by matching the rule:"] `hang4` ppr missing)
  hang4 = (`hang` 4)
  checkArgs spn t = go (emptySubst, [])
   where
    bad doc = lift (atFirst spn doc) *> mzero
    go st _ [] = pure st
    go _ [] _ = bad ("Too many arguments for use constraint:" `hang4` ppr t)
    go st (var : vars') (arg : args') =
      case argEquiv `containsCo` effectiveKind of
        Just coe → step st coe
        Nothing
          | (s, coe) : _ ←
              [ (s, coe)
              | (_, s) ← effectiveKind `match` argEquiv `runStateT` st
              , Just coe ← [argEquiv `containsCo` (castedSubst s `substTyAddInScope` varType var)]
              ] →
              step s coe
          | otherwise →
              bad
                ( "Malformatted Use constraint:" `hang4` ppr t
                    $$ ("Expected an argument of type" `hang4` ppr (varType var))
                    $$ ("but" `hang4` ppr arg)
                    $$ ("has type" `hang4` ppr (typeKind arg))
                )
     where
      argEquiv = equivClass (typeKind arg)
      effectiveKind = castedSubst st `substTyAddInScope` varType var
      step (σ', casts') coe = go (extendTvSubstAndInScope σ' var arg, (var, coe) : casts') vars' args'
  lookupName spn mdName occ =
    mkModuleNameFS mdName `findImportedModule` NoPkgQual >>= \case
      _ `Found` md → Just <$> md `lookupOrig` mkVarOccFS occ
      FoundMultiple _ → bad "Found multiple modules named"
      _ → bad "Could not find a module named"
   where
    bad m = Nothing <$ atFirst spn (m <+> quotes (ppr mdName))

  noWanteds = null wanteds

  sameKind = eqType `on` typeKind

  combineResults (TcPluginSolveResult _ solved new) (TcPluginSolveResult _ solved' new') =
    (solved ++ solved') `pluginOk` (new ++ new')

  -- \| The givens0 as goals to match rule premises against, each paired with the
  -- evidence it carries.

  cachedDict t = do
    i ←
      tcPluginIO
        do
          cache ← readIORef cacheRef
          maybe (length cache <$ cacheRef `writeIORef` (cache ++ [t])) pure (eqType t `findIndex` cache)
    CachedExpr (pure (Type (mkNumLitTy (fromIntegral i)))) `caseDictExpr` Var

  -- \| Canonicalizes a type with 'normaliseType', provided a bounded structural
  -- traversal first establishes that reducing its type family applications
  -- terminates within the budget.
  boundedNormalise env t =
    (reductionReducedType &&& reductionCoercion $! normaliseType env Nominal t) <$ 1000 `go` t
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

  -- Only equality wanteds and wanteds containing an actual coercion hole are
  -- separated out: bundling those into an emitted implication can create a
  -- cyclic coercion let-binding. Other wanteds remain in the bundle even when
  -- GHC has inserted a kind cast naming a given coercion variable.
  (coWanteds, otherWanteds) = isCoWanted `partition` wanteds
  isCoWanted (ctPred → p) =
    hasCoercionHoleTy p
      || any (isCoVarType . varType) (tyCoVarsOfTypeList p)
        && case p of
          EqPrimTy _ → True
          EqTy _ → True
          HEqTy _ → True
          _ → False

  solveCoWanteds goal openEv allowed lhs' rhs' = do
    let (selExpr, coTy) = ruleWitness goal lhs' rhs'
    sequence
      [ do
          coVar ← freshCo coTy
          pure
            ( EvExpr
                ( mkSingleAltCase
                    (selExpr `mkApps` [openEv])
                    coVar
                    DEFAULT
                    []
                    (Var coVar `mkCast` provCo Representational coTy p)
                )
            , coCt
            )
      | coCt@(ctPred → p@(EqPrimTy _)) ← coWanteds
      , allowed p
      , EqPrimTy [_, _, l, r] ← [rewritePred lhs' rhs' p]
      , l `eqTypeUpToCasts` r
      ]

  freshCo ty = (`mkCoVar` ty) <$> newNameM "ruleCo"

  -- \| Cast evidence along the coercion its goal was reached by.
  castEvidence (ev, coe) = ctEvExpr ev `mkCast` mkSubCo coe

  caseDictExpr dictExpr body = do
    dict ← (`mkLocalId` ManyTy) `flip` goal <$> newNameM "dict"
    pure (mkSingleAltCase dictExpr (ManyTy `mkWildValBinder` exprType dictExpr) (DataAlt (tyConSingleDataCon dictTc)) [dict] (body dict))
   where
    (dictTc, [goal]) = splitTyConApp (exprType dictExpr)

  defaultRewrite (ctPred → EqPrimTy tys) =
    pure (HEqTy tys, heqWrap tys)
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
  rewriteType miss app con cast resultKind target hit = goWith True
   where
    goWith aggressive = go
     where
      go ty
        | target `eqType` ty = hit
        | Just (inner, kco) ← splitCastTy_maybe ty = cast aggressive ty inner kco (go inner)
        | Just (tc, tys) ← splitTyConApp_maybe ty =
            listToMaybe
              [ result
              | (pre, post) ← drop 1 (reverse (zip (inits tys) (tails tys)))
              , target `eqType` mkTyConApp tc pre
              , Just result ← [foldM ((. go) . app) hit post]
              , resultKind result `eqType` typeKind ty
              ]
              `orElse` con ty tc (go <$> tys) (goWith False <$> tys)
        | Just (f, x) ← splitAppTy_maybe ty = fromMaybe (miss ty) (go f `app` go x)
        | otherwise = miss ty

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

  -- The kind cast to use after a kind-changing inner rewrite: if the outer
  -- kind mentions the old inner kind, update those occurrences and cast the
  -- rewritten inner to the updated outer kind. Otherwise the outer cast only
  -- related two definitionally equal kinds (for example through a closed
  -- family reduction), so drop it and let the surrounding rewrite recompute
  -- any kind arguments from the rewritten inner's own kind.
  castKind orig inner inner' =
    case go (typeKind orig) of
      (Any True, kind') → Just (provCo Nominal (typeKind inner') kind')
      _ → Nothing
   where
    go ty
      | typeKind inner `eqType` ty = (Any True, typeKind inner')
      | Just (ty', kco) ← splitCastTy_maybe ty = (`mkCastTy` kco) <$> go ty'
      | Just (tc, tys) ← splitTyConApp_maybe ty = mkTyConApp tc <$> traverse go tys
      | Just (f, x) ← splitAppTy_maybe ty = liftA2 mkAppTy (go f) (go x)
      | otherwise = (mempty, ty)
  rewritePred =
    rewriteType
      id
      ( \f x → do
          (_, _, dom, _) ← splitFunTy_maybe (typeKind f)
          guard (typeKind x `eqType` dom)
          pure (mkAppTy f x)
      )
      ( \orig tc tys safeTys →
          (orig `maybe` mkTyConApp tc)
            (fixPred tc tys `mplus` fixPred tc safeTys)
      )
      castPred
      typeKind
   where
    fixPred tc xs =
      fixWith
        eqType
        id
        tc
        xs
        (((. typeKind) .) . extractKind)
    castPred aggressive orig inner kco inner'
      | inner' `eqType` inner = orig
      | sameKind inner' inner = inner' `mkCastTy` kco
      | aggressive = maybe inner' (inner' `mkCastTy`) (castKind orig inner inner')
      | otherwise = orig

  rewriteCo =
    rewriteType
      mkNomReflCo
      ( \fCo xCo → do
          (_, _, domL, _) ← splitFunTy_maybe (lKind fCo)
          (_, _, domR, _) ← splitFunTy_maybe (rKind fCo)
          guard (lKind xCo `eqType` domL)
          guard (rKind xCo `eqType` domR)
          pure (mkAppCo fCo xCo)
      )
      ( \orig tc coes safeCoes →
          maybe
            (mkNomReflCo orig)
            (Nominal `mkTyConAppCo` tc)
            (fixCoes tc coes `mplus` fixCoes tc safeCoes)
      )
      castCo
      rKind
   where
    castCo aggressive orig inner kco innerCo@(coercionRKind → inner')
      | inner' `eqType` inner = mkNomReflCo orig
      | sameKind inner' inner = chain kco
      | aggressive = maybe dropCast chain (castKind orig inner inner')
      | otherwise = mkNomReflCo orig
     where
      chain kco' = dropCast `mkTransCo` gRefl inner' kco'
      dropCast = mkSymCo (gRefl inner kco) `mkTransCo` innerCo
    lKind = typeKind . coercionLKind
    rKind = typeKind . coercionRKind
    fixCoes tc coes =
      fixWith
        ( \c d →
            coercionLKind c `eqType` coercionLKind d
              && coercionRKind c `eqType` coercionRKind d
        )
        coercionRKind
        tc
        coes
        \tvi old dependent → do
          lhsKind ← extractKind tvi old (lKind dependent)
          rhsKind ← extractKind tvi old (rKind dependent)
          if lhsKind `eqType` rhsKind
            then Just (mkNomReflCo lhsKind)
            else do
              kindCo ← extractKindCo tvi old (mkKindCo dependent)
              guard
                ( coercionLKind kindCo `eqType` lhsKind
                    && coercionRKind kindCo `eqType` rhsKind
                )
              pure kindCo

  -- Fix kind arguments within a tycon’s binders while preserving any extra
  -- arguments (from an over-applied type family, say). A kind argument must
  -- follow the kind of the arguments it describes, so it is recomputed from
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
  -- Any trailing over-applied arguments must likewise have the kind required by
  -- the rewritten result kind after those recomputed kind arguments are
  -- substituted into it.
  fixWith eq argType tc xs f = do
    let tvs = tyConTyVars tc
        trailing = length tvs `drop` xs
    ys ←
      (++ trailing)
        <$> tvs `zip` xs `forM` \(tvi, x) →
          case catMaybes [(tvi `f` varType tvj) arg | (tvj, arg) ← tvs `zip` xs, tvj /= tvi] of
            [] → Just x
            c : cs → if eq c `all` cs then Just c else Nothing
    let subst = substTyWith tvs (argType <$> ys)
        trailingArgsOk _ [] = True
        trailingArgsOk kind (arg : rest)
          | Just (_, _, dom, res) ← splitFunTy_maybe kind =
              typeKind (argType arg) `eqType` dom && trailingArgsOk res rest
          | otherwise = False
    if and
      [ typeKind ak `eqType` subst (varType tv)
      | (tv, argType → ak) ← tvs `zip` ys
      ]
      && trailingArgsOk (subst (tyConResKind tc)) trailing
      then Just ys
      else Nothing

  -- Extract from @new@ the subkind corresponding to @tv@ in @old@.
  -- Decomposition only goes through injective constructors (and function
  -- arrows), so an equality between applications of a non-injective type
  -- family, such as @K k ~ K a@, never determines @k@.
  extractKind tv = go
   where
    go old new
      | Just tv == getTyVar_maybe old =
          Just new
      | Just (_, _, oldDom, oldRes) ← splitFunTy_maybe old
      , Just (_, _, newDom, newRes) ← splitFunTy_maybe new =
          oldDom `go` newDom `mplus` go oldRes newRes
      | Just (oldTc, oldTs) ← splitTyConApp_maybe old
      , Just (newTc, newTs) ← splitTyConApp_maybe new =
          msum
            [ r
            | oldTc == newTc
            , isInjectiveTyCon oldTc Nominal
            , oldTs `equalLength` newTs
            , r ← zipWith go oldTs newTs
            ]
      | Just (oldF, oldX) ← splitAppTy_maybe old
      , Just (newF, newX) ← splitAppTy_maybe new =
          oldF `go` newF `mplus` go oldX newX
      | otherwise = Nothing

  -- Extract from a coercion between two instantiations of a kind containing
  -- @tv@ a coercion between the corresponding instantiations of @tv@. Mirrors
  -- 'extractKind', decomposing only through injective constructors, so the
  -- result is derived from @co@ rather than fabricated.
  extractKindCo tv = go
   where
    go oldK co
      | Just tv == getTyVar_maybe oldK = Just co
      | Just (_, _, oldDom, oldRes) ← splitFunTy_maybe oldK =
          go oldDom (mkSelCo (SelFun SelArg) co)
            `mplus` go oldRes (mkSelCo (SelFun SelRes) co)
      | Just (oldTc, oldTs) ← splitTyConApp_maybe oldK =
          msum [go oldT (mkSelCo (SelTyCon i Nominal) co) | isInjectiveTyCon oldTc Nominal, (i, oldT) ← zip [0 ..] oldTs]
      | Just (oldF, oldX) ← splitAppTy_maybe oldK =
          ( do
              (coF, coX) ← splitAppCo_maybe co
              go oldF coF `mplus` go oldX coX
          )
            `mplus` ( do
                        -- A variable-headed application kind such as @f b@ can be
                        -- instantiated to an injective constructor application, so the
                        -- coercion itself is headed by that constructor rather than an
                        -- @AppCo@. Decompose its rightmost argument through the
                        -- constructor's injectivity to match @oldK@'s rightmost
                        -- argument.
                        let newL = coercionLKind co
                            newR = coercionRKind co
                        (newTcL, newTsL) ← splitTyConApp_maybe newL
                        (newTcR, newTsR) ← splitTyConApp_maybe newR
                        guard
                          ( newTcL == newTcR
                              && isInjectiveTyCon newTcL Nominal
                              && not (null newTsL)
                              && newTsL `equalLength` newTsR
                          )
                        go oldX (mkSelCo (SelTyCon (length newTsL - 1) Nominal) co)
                    )
      | otherwise = Nothing

  heqWrap tys = (scSel heqClass `mkTyApps` tys `mkApps`) . pure

  ruleWitness goal l r = (selExpr, snd (tcSplitPhiTy (exprType selExpr)))
   where
    selExpr
      | HEqTy _ ← goal = scSel heqClass `mkTyApps` [typeKind l, typeKind r, l, r]
      | otherwise = scSel eqClass `mkTyApps` [typeKind l, l, r]

  rewriteClassWanted goal openEv l r wanted
    | sourcePred `eqType` target = defaultRewrite wanted
    | isClassPred sourcePred, sameKind target sourcePred = castWanted target id
    | EqPrimTy targetTys ← target = castWanted (HEqTy targetTys) (heqWrap targetTys)
    | otherwise = defaultRewrite wanted
   where
    sourcePred = ctPred wanted
    target = rewritePred l r sourcePred
    (selExpr, coTy) = ruleWitness goal l r
    castWanted ty wrap = do
      coVar ← freshCo coTy
      let co = (l `rewriteCo` mkCoVarCo coVar) sourcePred
      -- Keep the rewritten predicate and its coercion in agreement: if the
      -- coercion rewriter could not reach @target@, leave the original wanted
      -- unchanged instead of emitting a cast that stops short.
      if coercionLKind co `eqType` sourcePred
        && coercionRKind co `eqType` target
        then
          pure
            ( ty
            , \e →
                mkSingleAltCase
                  (selExpr `mkApps` [openEv])
                  coVar
                  DEFAULT
                  []
                  ( wrap e
                      `mkCast` mkSubCo (mkSymCo co)
                  )
            )
        else defaultRewrite wanted

  pluginOk = TcPluginSolveResult []

  scSel = Var . (`classSCSelId` 0)

  gRefl = mkGReflRightCo Nominal

  provCo = mkUnivCo (PluginProv "constraint-rules")

  firstRep (((t₀, coe₀) : _) `EquivClass` _) =
    mkTransCo coe₀ `second` case t₀ of
      t `EApp` u →
        case firstRep t of
          (t', coet) → (mkAppTy t' *** mkAppCo coet) (firstRep u)
      c `ETyCon` ts →
        (mkTyConApp c *** Nominal `mkTyConAppCo` c) (unzip (firstRep <$> ts))
      EAtomic t → (t, mkNomReflCo t)

  containsCo = matchEquiv containsCo

  -- \| Match an 'EquivClass' structurally against a type, using the given
  -- recursive matcher for subterms.
  matchEquiv rec (ty' `EquivClass` _) ty = msum (go <$> ty')
   where
    go (inst, coe)
      | t' `EApp` u' ← inst
      , Just (t, u) ← splitAppTy_maybe ty =
          mkTransCo coe <$> liftA2 mkAppCo (t' `rec` t) (u' `rec` u)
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
                ++ [ mkTransCo (co' `mkTransCo` base) `second` x
                   | (base, edges, xs) ← [(mkSymCo co, if isNothing clhs then crhs else Nothing, lhs'), (co, if isNothing crhs then clhs else Nothing, rhs')]
                   , co' ← maybeToList edges
                   , x ← xs
                   ]
          )
          (merge k)
       where
        clhs = c `containsCo` fst (firstRep lhs)
        crhs = c `containsCo` fst (firstRep rhs)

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
        pure (maybe coe (mkTransCo coe . gRefl t) (x `lookup` casts))
      Nothing → do
        let (t, coe) = firstRep goal
            σ' = extendTvSubstAndInScope σ x t
        put (σ', casts)
        kindCo ← σ' `substTyAddInScope` varType x `match` goalKind
        modify (second ((x, kindCo) :))
        pure (coe `mkTransCo` gRefl t kindCo)
  match template ec = (flip match `matchEquiv` ec) template

  addMessageAt f spn doc = tcPluginIO (modifyIORef' msgsRef (f ((spn, doc) :)))

  atFirst = addMessageAt first

  trace key =
    forM_
      (key `lookup` [(key', ctSpan ct) | ct@(ctPred → TraceTy [isStrLitTy → Just key']) ← givens])
      . flip (addMessageAt second)
