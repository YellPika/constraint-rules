{-# LANGUAGE ApplicativeDo #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE UnicodeSyntax #-}
{-# LANGUAGE ViewPatterns #-}

module Data.Constraint.Rule.Plugin.Equiv (
  Equalities,
  EquivClass,
  equivClass,
  containsCo,
  MatchState (..),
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
import qualified Data.Functor as Functor
import Data.List.NonEmpty (NonEmpty (..), head, toList)
import Prelude hiding (head)

type Equalities = (?equalities ∷ [Coercion])

data EquivClass = EquivClass (NonEmpty (EquivInst, Coercion)) EquivClass

data EquivInst
  = EApp EquivClass EquivClass
  | ETyCon TyCon [EquivClass]
  | EAtomic Type

repr ∷ EquivClass → Type
repr = fst . head . flatten

flatten ∷ EquivClass → NonEmpty (Type, Coercion)
flatten (EquivClass t _) =
  t >>= \(t₀, coe₀) → second (mkTransCo coe₀) <$> flattenInst t₀

flattenInst ∷ EquivInst → NonEmpty (Type, Coercion)
flattenInst (EApp t u) = do
  (t', coet) ← flatten t
  bimap (mkAppTy t') (mkAppCo coet) <$> flatten u
flattenInst (ETyCon c ts) =
  bimap (mkTyConApp c) (mkTyConAppCo Nominal c) . Functor.unzip <$> traverse flatten ts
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

select ∷ [a] → [(a, [a])]
select [] = []
select (x : xs) =
  (x, xs) : (second (x :) <$> select xs)
