{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Constraint.Rule.Plugin.Equiv (
  Equalities,
  findEqualities,
  EquivClass,
  equivClass,
  contains,
  MatchState,
  initMatchState,
  castedSubst,
  match,
  matchAny,
) where

import Data.Constraint.Rule.Plugin.Prelude

import Control.Applicative
import Control.Monad
import Control.Monad.Trans.Class
import Control.Monad.Trans.State
import Data.Bifunctor
import Data.Constraint
import Data.List.NonEmpty (NonEmpty (..), head, toList)
import Prelude hiding (head)

type Equalities = (?equalities ∷ [Coercion])

findEqualities ∷ [Ct] → Dict Equalities
findEqualities cts = let ?equalities = eqs in Dict
 where
  eqs =
    [ ctEvCoercion (ctEvidence ct)
    | ct ← cts
    , getEqPredRole (ctPred ct) == Nominal
    , isEqPrimPred (ctPred ct)
    ]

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
  go (EApp t' u', coe) | Just (t, u) ← splitAppTy_maybe ty = do
    coe₁ ← rec t' t
    coe₂ ← rec u' u
    pure (mkTransCo coe (mkAppCo coe₁ coe₂))
  go (ETyCon c' ts', coe) | Just (c, ts) ← splitTyConApp_maybe ty = do
    guard (c == c' && length ts == length ts')
    coes ← traverse (uncurry rec) (zip ts' ts)
    pure (mkTransCo coe (mkTyConAppCo Nominal c coes))
  go (EAtomic t, coe) | eqType t ty = pure coe
  go _ = empty

contains ∷ EquivClass → Type → Bool
contains ty' ty = isJust (containsCo ty' ty)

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
  { matchSubst ∷ TCvSubst
  , matchCasts ∷ [(TyVar, Coercion)]
  }

-- | An initial matching state with no kind coercions recorded yet.
initMatchState ∷ TCvSubst → MatchState
initMatchState σ = MatchState σ []

-- | The substitution with every matched type cast to its rule variable's
-- declared kind.
castedSubst ∷ MatchState → TCvSubst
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
