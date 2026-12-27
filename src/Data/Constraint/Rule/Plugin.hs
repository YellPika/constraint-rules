{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE LambdaCase #-}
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
import Data.List (find, findIndex, nub, partition, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Proxy
import GHC.Core.TyCo.Rep (UnivCoProvenance (PluginProv))
import qualified GHC.Data.Strict as Strict
import GHC.Definitions.TH
import GHC.TypeLits

type Types = [Type]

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

type Message = (SrcSpan, SDoc)
data EquivClass = EquivClass (NonEmpty (EquivInst, Coercion)) EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

-- | Matching threads both the substitution and the kind coercion each rule
-- variable was instantiated along. The substitution stores the goal's raw type
-- for later matching, while the kind coercion records how to cast that type to
-- the rule variable's declared kind when the rule is applied.
data MatchState = MatchState
  { matchSubst ∷ Subst
  , matchCasts ∷ [(TyVar, Coercion)]
  }

data Rule = Rule
  { ruleDef ∷ Var
  , ruleState ∷ MatchState
  , ruleVars ∷ [Var]
  , ruleCts ∷ Types
  , ruleGoal ∷ RuleGoal
  , ruleLoc ∷ CtLoc
  , ruleElt ∷ Maybe GlobalRdrElt
  }

instance Outputable Rule where
  ppr Rule{..} =
    hsep
      [ ppr ruleDef
      , ppr [(var, t) | var ← ruleVars, Just t ← [lookupTyVar (matchSubst ruleState) var]]
      , "∷"
      , "∀"
      , ppr ruleVars
      , "."
      , ppr ruleCts
      , "⇒"
      , ppr ruleGoal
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

instance Outputable RuleGoal where
  ppr g =
    hsep case g of
      IntroGoal goal _ → [ppr goal, "(Intro)"]
      DerivGoal goal → [ppr goal, "(Deriv)"]
      SimplGoal lhs rhs → [ppr lhs, "~", ppr rhs, "(Simpl)"]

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
                  ( \(_, _, ref) → do
                      flags ← unsafeTcPluginTcM getDynFlags
                      let atStart (srcSpanStart → RealSrcLoc loc _) =
                            srcLocLine loc == 1 && srcLocCol loc == 1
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
                      (errs, warns) ← tcPluginIO (readIORef ref)
                      traverse_ (\(spn, doc) → unsafeTcPluginTcM (addErrAt spn (pluginDiagnostic ErrorWithoutFlag doc))) (undup errs)
                      traverse_ (uncurry pluginWarnAt) (undup warns)
                  )
              )
          )
    , pluginRecompile = purePlugin
    }

solve ∷ (Dict Definitions, IORef Types, IORef ([Message], [Message])) → EvBindsVar → [Ct] → [Ct] → TcPluginM TcPluginSolveResult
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
        , getEqPredRole (ctPred ct) == Nominal
        , isEqPrimPred (ctPred ct)
        ]
  trace @"Constraints"
    ( hang (text "Givens:") 4 (ppr givens)
        $$ hang (text "Wanteds:") 4 (ppr wanteds)
    )

  trace @"Equalities"
    (ppr (map (\x → hsep [ppr x, "∷", ppr (coercionKind x)]) ?equalities))

  (cachedTys, givens') ←
    partitionEithers
      <$> traverse
        ( \ct → case ctPred ct of
            CachedTy [isNumLitTy → Just i] →
              Left
                <$> tcPluginIO ((!! fromIntegral i) <$> readIORef ?cache)
            _ → pure (Right ct)
        )
        givens
  let ?cached = cachedTys
  trace @"Cached" (ppr ?cached)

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
        <$> traverse
          ( \ct → case ctPred ct of
              UseTy [ruleUsageTy → Just kind, RuleSpecTy [RuleNameTy [isStrLitTy → Just md, isStrLitTy → Just nm], goArgs → Just args]] →
                maybe (Right ct) Left
                  <$> runMaybeT do
                    name ← MaybeT (lookupName (ctSpan ct) md nm)
                    rule ← MaybeT (makeRule Nothing (ctLoc ct) kind name)
                    casts ← checkArgs (ctSpan ct) emptySubst (ctPred ct) (ruleVars rule) args
                    pure rule{ruleState = MatchState (mkTvSubstPrs (zip (ruleVars rule) args)) casts}
              t@(UseTy _) →
                Right ct <$ addErrorMessageAt (ctSpan ct) (hang "Malformatted Use constraint:" 4 (ppr t))
              _ → pure (Right ct)
          )
          givens'
    defaults ← do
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
    -- Specified rules take precedence over default rules. Ignore constraints
    -- only suppress default rules; explicitly requested rules still apply.
    pure
      ( sortOn
          ruleUsage
          ( specifieds
              ++ filter (\rule → (ruleUsage rule, varName (ruleDef rule)) `notElem` ignored) defaults
          )
      , remaining
      )
  trace @"Rules" (ppr rules)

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
                      maybe
                        (instTemplate, mkNomReflCo instTemplate)
                        (\(Reduction co t) → (t, co))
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
                          trace @"Intro"
                            ( hang (text "Applying Intro") 4 (ppr rule)
                                $$ text "with"
                                  <+> ppr σ'
                            )

                          openEv ← caseDictExpr (mkRuleExpr ruleDef (reverse ts) (map ctEvExpr evs)) Var
                          -- The rule's evidence proves the goal as written, while the match
                          -- connects its canonical form to the wanted; chain the goal's reduction
                          -- and the instantiation's reduction in front of the match's coercion to
                          -- get from written to wanted. Each reduction is reflexive when nothing
                          -- reduces, and 'mkTransCo' then drops it, leaving the old cast.
                          pure (pluginOk [(EvExpr (mkCast openEv (mkSubCo (mkTransCo (mkTransCo (substCo σ' goalCo) instCo) (mkSymCo coe)))), ct)] (map mkNonCanonical evs))
                      | ct ← wanteds
                      , (coe, matchState) ← runStateT (match template' (equivClass (ctPred ct))) ruleState
                      ]
                    )
                DerivGoal _ →
                  ( []
                  , [ do
                        trace @"Deriv"
                          ( hang (text "Applying Deriv") 4 (ppr rule)
                              $$ text "with"
                                <+> ppr (castedSubst matchState)
                          )
                        cachedExpr ← cachedTerm (dictGoal ruleExpr)
                        openEv ← caseDictExpr ruleExpr Var
                        cachedEv ← caseDictExpr cachedExpr Var
                        emitGivens evBinds ruleLoc [openEv, cachedEv] wanteds
                    | not (null wanteds)
                    , (evs, matchState) ← runStateT (matchAny ruleCts (givenGoals givens'')) ruleState
                    , args ← maybeToList (typeArgs (castedSubst matchState) ruleVars)
                    , let ruleExpr = mkRuleExpr ruleDef args (map castEvidence evs)
                    , not (isCached (dictGoal ruleExpr))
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
                    successes =
                      [ do
                          trace @"Simpl"
                            ( hang (text "Applying Simpl") 4 (ppr rule)
                                $$ text "with"
                                  <+> ppr σ'
                            )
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
                                Case
                                  (selExpr `mkApps` [Var dict])
                                  coVar
                                  target
                                  [ Alt
                                      DEFAULT
                                      []
                                      ( mkCast
                                          (ctEvExpr (ctEvidence ct))
                                          ( mkSubCo
                                              ( rewriteType
                                                  (eqType lhs')
                                                  (mkCoVarCo coVar)
                                                  mkNomReflCo
                                                  (\tc coes → mkTyConAppCo Nominal tc (fixKinds (tyConTyVars tc) coes kindCoOf))
                                                  mkAppCo
                                                  source
                                              )
                                          )
                                      )
                                  ]
                              ev ← newGiven evBinds (ctLoc ct) target rewrittenExpr
                              cachedGiven ← newGiven evBinds ruleLoc (exprType cachedEv) cachedEv
                              pure (pluginOk [] (map mkNonCanonical [ev, cachedGiven]))
                            else do
                              openEv ← caseDictExpr ruleExpr Var
                              baseResult ← emitGivens evBinds ruleLoc [openEv, cachedEv] otherWanteds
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
                                    -- coercion, as 'kindCoOf' does for kind arguments. The cast
                                    -- lives in the @Case@ body, where @coVar@ is in scope.
                                    pure
                                      ( EvExpr
                                          ( Case
                                              (selExpr `mkApps` [openEv])
                                              coVar
                                              (ctPred coCt)
                                              [ Alt
                                                  DEFAULT
                                                  []
                                                  ( mkCast
                                                      (Var coVar)
                                                      (mkUnivCo (PluginProv "constraint-rules") Representational coTy (ctPred coCt))
                                                  )
                                              ]
                                          )
                                      , coCt
                                      )
                                  pure (combineResults [pluginOk coResults [], baseResult])
                      | (ct, _, lhsState) ← lhsMatches
                      , (evs, matchState) ← premiseMatches lhsState
                      , let σ' = castedSubst matchState
                            ruleExpr = mkRuleExpr ruleDef (fromMaybe [] (typeArgs σ' ruleVars)) (map castEvidence evs)
                            goal = dictGoal ruleExpr
                            source = ctPred ct
                            lhs' = substTyAddInScope σ' lhs
                            rhs' = substTyAddInScope σ' rhs
                            (selExpr, coTy) = ruleWitness goal lhs' rhs'
                            target =
                              rewriteType
                                (eqType lhs')
                                rhs'
                                id
                                (\tc tys → mkTyConApp tc (fixKinds (tyConTyVars tc) tys (kindDom . typeKind)))
                                mkAppTy
                                source
                      , not (isCached goal)
                      ]
                    failures =
                      [ addWarningMessageAt
                          (ctSpan ct)
                          ( hang
                              (hsep ["Rule", quotes (ppr ruleDef), "could not discharge its premises:"])
                              4
                              (vcat (map ppr (if null ps then premises else ps)))
                          )
                      | not noWanteds
                      , (ct, child, lhsState) ← lhsMatches
                      , let premises = map (substTyAddInScope (castedSubst lhsState)) ruleCts
                            ps = filter (\p → all (\(ec, _) → null (runStateT (match p ec) lhsState)) (givenGoals givens'')) premises
                      , eqType child (ctPred ct)
                      , null (premiseMatches lhsState)
                      ]

                    (coWanteds, otherWanteds) = partition (any (isCoVarType . varType) . tyCoVarsOfTypeList . ctPred) wanteds

                    freshCo ty = (`mkCoVar` ty) <$> unsafeTcPluginTcM (newName (mkVarOcc "ruleCo"))

                    -- The superclass selector that extracts the nominal equality witness from a
                    -- rule’s dictionary, instantiated at the rule’s equality types, alongside the
                    -- type of that witness. Supports both @(~)@ and @(~~)@ rule goals.
                    ruleWitness t l r
                      | HEqTy _ ← t = mkSel heqClass [typeKind l, typeKind r, l, r]
                      | otherwise = mkSel eqClass [typeKind l, l, r]

                    -- Instantiate a selector at the given types, returning it alongside the
                    -- type of the witness it computes.
                    mkSel cl tys =
                      let selExpr = Var (classSCSelId cl 0) `mkTyApps` tys
                       in (selExpr, snd (tcSplitPhiTy (exprType selExpr)))

                    -- Lift a nominal equality @co ∷ lhs ~# rhs@ through the structure of @ty@,
                    -- mirroring the target rewrite above: the result witnesses
                    -- @ty ~# replaceType lhs rhs ty@.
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
                    -- @kindOf@ yields the kind argument value itself: @kindDom . typeKind@ on
                    -- the type side, since @typeKind@ gives the whole kind (@k -> Type@) whose
                    -- domain is the kind argument, and @kindCoOf@ on the coercion side, since
                    -- @mkKindCo@ already yields the kind coercion itself.
                    fixKinds tvs xs kindOf =
                      zipWith
                        ( \tvi x →
                            maybe
                              x
                              (\(_, xj) → kindOf xj)
                              ( find
                                  (\(tvj, _) → tvj /= tvi && eqType (kindDom (varType tvj)) (mkTyVarTy tvi))
                                  (zip tvs xs)
                              )
                        )
                        tvs
                        xs
                        ++ drop (length tvs) xs

                    children t =
                      t
                        : concatMap
                          children
                          ( case t of
                              (splitAppTy_maybe → Just (t₁, t₂)) → [t₁, t₂]
                              (splitTyConApp_maybe → Just (_, ts)) → ts
                              (splitFunTy_maybe → Just (_, _, t₁, t₂)) → [t₁, t₂]
                              (splitCastTy_maybe → Just (t₁, _)) → [t₁]
                              _ → []
                          )

                    -- \| The domain of a function kind, or the kind itself if it is not a function
                    -- kind. Used to recompute a kind argument whose dependent binder ranges over a
                    -- function kind (e.g. @f ∷ k → Type@ fixes the kind argument to @k@).
                    kindDom ty = maybe ty (\(_, _, dom, _) → dom) (splitFunTy_maybe ty)

                    -- \| Fabricate the coercion for a tycon's kind-argument slot. @dependent@ is the
                    -- coercion standing in for the dependent argument; its ends' kinds are function
                    -- kinds whose domains are the kind arguments on each side (@f ∷ k → Type@ pins
                    -- @k@). Those domains are generally unequal, and no proof relates them, so the
                    -- slot is filled with a plugin-provenance 'UnivCo' rather than a real equality.
                    kindCoOf dependent =
                      if eqType lhsKindArg rhsKindArg
                        then mkKindCo dependent
                        else mkUnivCo (PluginProv "constraint-rules") Nominal lhsKindArg rhsKindArg
                     where
                      lhsKindArg = kindDom (typeKind (coercionLKind dependent))
                      rhsKindArg = kindDom (typeKind (coercionRKind dependent))
                   in
                    (failures, successes)
        case oks of
          [] → do
            sequence_ skipped
            trace @"Rules" (hang (text "Rule not applicable:") 4 (ppr rule))
            loopRules remainingRules
          _ : _ → do
            unsafeTcPluginTcM (addUsedGREs NoDeprecationWarnings (maybeToList ruleElt))
            combineResults <$> sequenceA oks
  loopRules rules
 where
  makeRule ruleElt ruleLoc kind name = runMaybeT do
    ruleDef ←
      MaybeT do
        local ← unsafeTcPluginTcM (tcLookupLcl_maybe name)
        case local of
          Just ATcId{..} → pure (Just tct_id)
          _ → do
            global ← unsafeTcPluginTcM (tcLookupImported_maybe name)
            case global of
              Succeeded (AnId x) → pure (Just x)
              _ → Nothing <$ trace @"Lookup" ("Could not lookup variable" <+> ppr name)
    spn ← lift (ruleSpan ruleElt ruleLoc name)
    (ruleVars, ruleCts, goalTy) ←
      case tcSplitForAllTyVars (varType ruleDef) of
        (vars, tcSplitPhiTy → (cts, DictTy [t])) → pure (vars, cts, t)
        _ →
          reportRuleError
            ruleElt
            spn
            (hang "Malformatted Use constraint:" 4 (hsep [ppr name, "∷", ppr (varType ruleDef)]))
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
        maybe empty (\(Reduction co ct') → pure (IntroGoal ct' co)) (boundedNormalise env goalTy)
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
          filter
            (`notElem` tyCoVarsOfTypesList ((case ruleGoal of SimplGoal lhs _ → lhs : ruleCts; _ → ruleCts) ++ map varType ruleVars))
            ruleVars
    case kind of
      Intro → pure ()
      _ →
        if null missing
          then pure ()
          else
            reportRuleError
              ruleElt
              spn
              (hang (hsep ["Rule", quotes (ppr name), "has type variables that cannot be inferred by matching the rule:"]) 4 (ppr missing))
    pure Rule{ruleState = MatchState emptySubst [], ..}
   where
    -- \| Malformed default rules must not break modules that merely import them.
    reportRuleError ruleElt' spn' doc = do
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
      empty

    -- Uses the definition site for imported default rules, falling back to the
    -- current source location when that span is unavailable (for example, for
    -- rules from external packages). Explicit rule requests use the request site.
    ruleSpan (Just _) _ name' =
      if isGoodSrcSpan spn'
        then pure spn'
        else unsafeTcPluginTcM getSrcSpanM
     where
      spn' = nameSrcSpan name'
    ruleSpan Nothing loc _ = pure (RealSrcSpan (ctLocSpan loc) Strict.Nothing)
  ruleUsage Rule{ruleGoal = IntroGoal _ _} = Intro
  ruleUsage Rule{ruleGoal = DerivGoal _} = Deriv
  ruleUsage Rule{ruleGoal = SimplGoal _ _} = Simpl
  checkArgs _ _ _ _ [] = pure []
  checkArgs spn _ t [] _ =
    lift (addErrorMessageAt spn (hang "Too many arguments for use constraint:" 4 (ppr t)))
      *> empty
  checkArgs spn σ t (var : vars) (arg : args) =
    case containsCo (equivClass (typeKind arg)) (substTyAddInScope σ (varType var)) of
      Just coe → ((var, coe) :) <$> checkArgs spn (extendTvSubstAndInScope σ var arg) t vars args
      Nothing →
        lift
          ( addErrorMessageAt
              spn
              ( hang "Malformatted Use constraint:" 4 (ppr t)
                  $$ hang "Expected an argument of type" 4 (ppr (varType var))
                  $$ hang "but" 4 (ppr arg)
                  $$ hang "has type" 4 (ppr (typeKind arg))
              )
          )
          *> empty
  lookupName spn mdName occ = do
    result ← findImportedModule (mkModuleNameFS mdName) NoPkgQual
    case result of
      Found _ md → Just <$> lookupOrig md (mkVarOccFS occ)
      FoundMultiple _ → bad "Found multiple modules named"
      _ → bad "Could not find a module named"
   where
    bad msg = Nothing <$ addErrorMessageAt spn (msg <+> quotes (ppr mdName))

  combineResults =
    foldr
      (\(TcPluginSolveResult _ solved new) (TcPluginSolveResult _ solved' new') → pluginOk (solved ++ solved') (new ++ new'))
      (pluginOk [] [])

  -- \| The givens0 as goals to match rule premises against, each paired with the
  -- evidence it carries.

  cachedTerm t =
    CachedExpr . (: []) . Type . mkNumLitTy . fromIntegral
      <$> tcPluginIO
        do
          cache ← readIORef ?cache
          maybe (length cache <$ writeIORef ?cache (cache ++ [t])) pure (findIndex (eqType t) cache)

  isCached t = any (eqType t) ?cached

  -- \| Canonicalizes a type with 'normaliseType', provided a bounded structural
  -- traversal first establishes that reducing its type family applications
  -- terminates within the budget.
  boundedNormalise env t = normaliseType env Nominal t <$ go (1000 ∷ Int) t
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
      | Just (_, mult, arg, res) ← splitFunTy_maybe ty = foldlM go budget [mult, arg, res]
      | Just (tv, body) ← splitForAllTyVar_maybe ty = foldlM go budget [varType tv, body]
      | Just (ty', _) ← splitCastTy_maybe ty = go budget ty'
      | otherwise = pure budget

  goArgs (NilTy [_]) = Just []
  goArgs (ConsTy [_, RuleArgTy [_, x], xs]) = (x :) <$> goArgs xs
  goArgs _ = Nothing

  ruleUsageTy (IntroTy []) = Just Intro
  ruleUsageTy (DerivTy []) = Just Deriv
  ruleUsageTy (SimplTy []) = Just Simpl
  ruleUsageTy _ = Nothing

  -- The source span a constraint was made at.
  ctSpan loc = RealSrcSpan (ctLocSpan (ctLoc loc)) Strict.Nothing

  -- \| A local binder, with the argument flag the plugin always uses.
  localId = flip mkLocalId ManyTy

  -- \| A wildcard local binder, with the argument flag the plugin always uses.
  valBinder = mkWildValBinder ManyTy

  givenGoals cts = [(equivClass (ctPred ct), ctEvidence ct) | ct ← cts]

  -- \| Cast evidence along the coercion its goal was reached by.
  castEvidence (ev, coe) = mkCast (ctEvExpr ev) (mkSubCo coe)

  mkRuleExpr ruleDef args evs =
    Var ruleDef
      `mkTyApps` args
      `mkApps` evs

  -- \| The constraint a rule dictionary proves, which is the type argument of the
  -- dictionary's type constructor.
  dictGoal ruleExpr = goal
   where
    DictTy [goal] = exprType ruleExpr

  caseDictExpr dictExpr body = do
    dict ← (`localId` goal) <$> unsafeTcPluginTcM (newName (mkVarOcc "dict"))
    pure (mkSingleAltCase dictExpr (valBinder (exprType dictExpr)) (DataAlt dictDataCon) [dict] (body dict))
   where
    (dictTc, [goal]) = splitTyConApp (exprType dictExpr)
    [dictDataCon] = tyConDataCons dictTc

  typeArgs = traverse . lookupTyVar

  emitGivens evBinds0 loc givens0 [] =
    pluginOk [] . map mkNonCanonical <$> traverse (newGiven evBinds0 loc <$> exprType <*> id) givens0
  emitGivens _ loc givens0 wanteds0 = do
    (output, sel) ←
      case outputs of
        [t] → pure (t, const . const)
        _ → do
          tupleCls ← tcLookupClass (cTupleTyConName (length wanteds0))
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

    ev ← newWanted loc (mkInvisFunTys (map exprType givens0) output)
    vars ← traverse (\t → (`localId` t) <$> unsafeTcPluginTcM (newName (mkVarOcc "x"))) outputs
    let evs = zipWith (\ct x → unmap (ctPred ct) (sel (mkApps (ctEvExpr ev) givens0) vars x)) wanteds0 vars
    trace @"EmitGivens"
      ( hang (text "Adding") 4 (ppr ev)
          $$ hang (text "Replacing") 4 (ppr (map (\e → hsep [ppr e, "∷", ppr (exprType e)]) evs))
      )

    pure (pluginOk (zip (map EvExpr evs) wanteds0) [mkNonCanonical ev])
   where
    remap (EqPrimTy tys) = HEqTy tys
    remap t = t
    unmap (EqPrimTy tys) e = Var (classSCSelId heqClass 0) `mkTyApps` tys `mkApps` [e]
    unmap _ e = e
    outputs = map (remap . ctPred) wanteds0

  pluginOk = TcPluginSolveResult []

  firstRep (EquivClass ((t₀, coe₀) :| _) _) = second (mkTransCo coe₀) (go t₀)
   where
    go (EApp t u) =
      case firstRep t of
        (t', coet) → bimap (mkAppTy t') (mkAppCo coet) (firstRep u)
    go (ETyCon c ts) =
      bimap (mkTyConApp c) (mkTyConAppCo Nominal c) (Functor.unzip (map firstRep ts))
    go (EAtomic t) = (t, mkNomReflCo t)

  containsCo = matchEquiv containsCo

  -- \| Match an 'EquivClass' structurally against a type, using the given
  -- recursive matcher for subterms.
  matchEquiv rec (EquivClass ty' _) ty = asum (go <$> ty')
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
          mkTransCo coe . mkTyConAppCo Nominal c <$> zipWithM rec ts' ts
    go (EAtomic t, coe) | eqType t ty = pure coe
    go _ = empty

  equivClass (input ∷ Type) = go ?equalities input
   where
    go [] t = sing t
    go (eq@(coercionKind → Pair lhs rhs) : eqs) t =
      close eq (go eqs lhs) (go eqs rhs) (go eqs t)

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
          (fmap (first mergeInst) (t :| (ts ++ lhs'' ++ rhs'')))
          (merge k)
       where
        clhs = c `containsCo` (fst . firstRep) lhs
        crhs = c `containsCo` (fst . firstRep) rhs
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

  -- \| The substitution with every matched type cast to its rule variable's
  -- declared kind.
  castedSubst (MatchState subst casts) = foldl' castVar subst casts
   where
    castVar σ (x, co)
      | isReflCo co = σ
      | Just t ← lookupTyVar σ x = extendTvSubstAndInScope σ x (mkCastTy t co)
      | otherwise = σ

  castMatched kindCo t coe =
    if isReflCo kindCo then coe else mkTransCo coe (mkGReflRightCo Nominal t kindCo)

  match ∷ Type → EquivClass → StateT MatchState [] Coercion
  match template goal@(EquivClass _ goalKind) | Just x ← getTyVar_maybe template = do
    st ← get
    case lookupTyVar (matchSubst st) x of
      Just t → do
        coe ← lift (maybeToList (goal `containsCo` t))
        pure case lookup x (matchCasts st) of
          Just kindCo → castMatched kindCo t coe
          Nothing → coe
      Nothing →
        let (t, coe) = firstRep goal
            σ' = extendTvSubstAndInScope (matchSubst st) x t
         in do
              put st{matchSubst = σ'}
              kindCo ← match (substTyAddInScope σ' (varType x)) goalKind
              state \st' → (castMatched kindCo t coe, st'{matchCasts = (x, kindCo) : matchCasts st'})
  match template ec = matchEquiv (flip match) ec template

  -- \| Matches templates against the givens without consuming them, so
  -- coinciding premises (e.g. @(C a, C a)@) can be discharged from a single
  -- given.
  matchAny templates goals =
    forM templates \template → do
      (goal, x) ← lift goals
      coe ← match template goal
      pure (x, coe)

  addErrorMessageAt spn doc =
    tcPluginIO (modifyIORef' ?messages (first ((spn, doc) :)))

  addWarningMessageAt spn doc =
    tcPluginIO (modifyIORef' ?messages (second ((spn, doc) :)))

  trace ∷ ∀ key. ((?messages ∷ IORef ([Message], [Message])), (?traceKeys ∷ [(FastString, SrcSpan)]), KnownSymbol key, TraceKey key) ⇒ SDoc → TcPluginM ()
  trace doc = traverse_ (`addWarningMessageAt` doc) (lookup (fsLit (symbolVal (Proxy @key))) ?traceKeys)
