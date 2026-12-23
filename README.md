# constraint-rules

This package provides a GHC plugin to facilitate the implementation of custom type checking rules, _without_ the need to implement a new type checker plugin every time. To use this plugin, add the following line to the top of the file for which you would like to use the extension:

```haskell
{-# OPTIONS_GHC -fplugin=Data.Constraint.Rule.Plugin #-}
```

Three types of rules are supported:

* _Introduction_ rules replace wanted constraints with other wanted constraints. They are declared as

  ```haskell
  myIntroRule ∷ (C₁, ..., Cₙ) ⇒ Dict C
  myIntroRule = ...
  ```

  Whenever `C` appears as a wanted contraint, it is replaced by the set of constraints `C₁, ..., Cₙ`.

* _Derivation_ rules add additional constraints to the set of given constraints. They are declared as

  ```haskell
  myDerivRule ∷ (C₁, ..., Cₙ) ⇒ Dict C
  myDerivRule = ...
  ```

  Any type variables appearing in `C` must also appear in at least one of `C₁, ..., Cₙ`. Whenever the constraints `C₁, ..., Cₙ` appear as given constraints, the constraint `C` is added to set of given constraints.

* _Simplification_ rules add new equalities to the set of given constraints. They are declared as

  ```haskell
  mySimplRule ∷ (C₁, ..., Cₙ) ⇒ Dict (P ~ Q)
  mySimplRule = ...
  ```

  Any type variables appearing in `Q` must also appear in `P` or in at least one of `C₁, ..., Cₙ`. Whenever the constraints `C₁, ..., Cₙ` appear as given constraints and the pattern `P` appears in a wanted constraint, or in a given constraint that is not a class constraint, the constraint `P ~ Q` is added to the set of given constraints. If `P` appears in a given class constraint and there are no pending wanted constraints, the plugin instead replaces that given constraint with the corresponding constraint containing `Q`.

## Usage

Suppose we have the introduction rule `plusNat`, and we'd like to use it to type check `example`:

```haskell
import Data.Constraint (Dict (..))
import GHC.TypeNats (KnownNat, type (+))

plusNat ∷ (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
plusNat = ...

example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = Dict -- Error: unsatisfied `KnownNat (5 + n)` constraint.
```

By default, the plugin does not apply a rule unless explicitly told to. We can instruct the plugin solve the unsatisfied `KnownNat (5 + n)` constraint using `plusNat` by adding an `Intro` constraint to the context:

```haskell
import Data.Constraint.Rule (Intro)
import Data.Constraint.Rule.TH (spec)

example ∷ (Intro $(spec 'plusNat), KnownNat n) ⇒ Dict (KnownNat (5 + n))
example = Dict -- Works!
```

`Intro` constraints have trivial instances, so any code calling `example` need not worry about providing an instance. Another way to do this without changing the type signature of `example` is to use the `withIntro` function, which has the signature `withIntro ∷ Proxy a → (Intro a ⇒ r) → r`:

```haskell
import Data.Constraint.Rule (withIntro)
import Data.Constraint.Rule.TH (spec)

example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = withIntro $(spec 'plusNat) Dict -- Works!
```

A rule's quantified type variables can be supplied at the quote, as a list of typed brackets given to `specWith`; the rule's goal is instantiated before matching, so `plusNat`'s `m + n` becomes `5 + n`:

```haskell
import Data.Constraint.Rule.TH (specWith)

example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = withIntro $(specWith 'plusNat [[t| (5 ∷ Nat) |]]) Dict -- Works!
```

The arguments are a list, not further arguments of `spec`: GHC cannot determine the quote monad of a `[t| ... |]` bracket through an overloaded argument, because selecting the instance would need the monad the instance fixes, so `$(spec 'plusNat [t| (5 ∷ Nat) |])` does not elaborate at all.

Lastly, we can instruct the plugin to use `plusNat` _by default_ by adding an annotation to `plusNat`:

```haskell
import Data.Constraint.Rule (RuleUsage (..))

{-# ANN plusNat Intro #-}
plusNat ∷ (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
plusNat = ...
```

Note that rules annotated in this manner are only applied automatically when they are imported. It is the name of the rule that matters, so a module that imports `MyRules` with an explicit import list that leaves `plusNat` out does not get the rule either.

```haskell
import MyRules (plusNat)

example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = Dict -- Works!
```

This restriction exists to prevent rule implementors from accidentally creating an infinite loop. If the restriction didn't exist, the following code would pass the type checker but cause an infinite loop at runtime:

```haskell
{-# ANN plusNat Intro #-}
plusNat ∷ (KnownNat m, KnownNat n) ⇒ Dict (KnownNat (m + n))
plusNat = Dict
```

If you would like to prevent a rule from being applied by default, you must introduce a `NoIntro` constraint into the context of the expression being type checked. Explicitly requested rules are still applied:

```haskell
import MyRules (plusNat)
import Data.Constraint.Rule (NoIntro)
import Data.Constraint.Rule.TH (ref)

example ∷ (NoIntro $(ref 'plusNat), KnownNat n) ⇒ Dict (KnownNat (5 + n))
example = Dict -- Unsatisfied `KnownNat (5 + n)` constraint.
```

This can also be achieved using the `ignoreIntro` function:

```haskell
import MyRules (plusNat)
import Data.Constraint.Rule (ignoreIntro)
import Data.Constraint.Rule.TH (ref)

example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = ignoreIntro $(ref 'plusNat) Dict -- Unsatisfied `KnownNat (5 + n)` constraint.
```

For derivation rules, prefer the `NoDeriv` constraint in a type signature: the plugin applies derivation rules as soon as it sees a round with no wanted constraints, which can happen before a locally introduced `ignoreDeriv` reaches the givens. A locally introduced `ignoreIntro` does not have this problem, because an introduction rule needs a wanted constraint and that wanted is not created until the body is type checked. A locally introduced `ignoreSimpl` behaves the same way when it suppresses simplification of a wanted, but its no-wanted path can rewrite a given inherited from an enclosing scope, which is then already rewritten inside the body.

`Use` and `Ignore` constraints have universal instances, so GHC may warn about simplifiable class constraints under `-Wall`. Add `{-# OPTIONS_GHC -Wno-simplifiable-class-constraints #-}` to silence that warning if necessary.

## Use Cases

**Automatically Solving Known\* Constraints.** As shown in the example, this plugin can be used to automatically solve `KnownNat` constraints. Unlike the [ghc-typelits-knownnat](https://hackage.haskell.org/package/ghc-typelits-knownnat) package, this plugin can also be used to solve `KnownSymbol` constraints, and any other constraints of a similar nature.

**Automatically Solving Type Equalities.** Simplification rules can be used to automatically solve type equality constraints. For example, one can define a rule for the commutativity of addition:

```haskell
{-# ANN plusCommutes Simpl #-}
plusCommutes ∷ Dict ((x + y) ~ (y + x))
plusCommutes = ...
```

Unlike the [typelevel-rewrite-rules](https://hackage.haskell.org/package/typelevel-rewrite-rules) package, simplification rules do not repeatedly rewrite existing constraints; they add equality constraints to the context, and directly replace a given class constraint whose type contains the rewritten pattern when there are no pending wanted constraints. For example, if we want to solve the constraint `x + 5 ~ y`, the plugin will generate the constraints `x + 5 ~ 5 + x` and `5 + x ~ x + 5` and then stop (instead of endlessly rewriting `x + 5 → 5 + x → x + 5 → ...`). Thus this plugin terminates in many cases where `typelevel-rewrite-rules` won't.

Note that a full set of rules for associativity and commutativity might cause a blowup in the number of given constraints, so this approach should only be used for small problems. For a more robust solution, see the [ghc-typelits-natnormalise](https://hackage.haskell.org/package/ghc-typelits-natnormalise) package.

# Q & A

**What happens if I give a 'bad' rule implementation?** If your rule implementation evaluates to `⊥`, then this will manifest _at runtime_ whenever a constraint produced by your rule is used.

```haskell
badEq ∷ Dict (Eq a)
badEq = error "badEq"

uhOh ∷ a → Bool
uhOh x = withIntro $(spec 'badEq) (x == x)

> uhOh "OH NO"
*** Exception: badEq
```

**Can this break class coherence?** Yes and no.

We can easily break coherence if we use `unsafe*` functions to implement a rule that synthesizes a new class instance.

If we ignore `unsafe*` functions, it is possible to implement a rule that evaluates to `⊥`:

```haskell
{-# ANN badEq Intro #-}
badEq ∷ Dict (Eq a)
badEq = error "badEq"
```

However, this (should be) the _only_ way in which incoherence arises. If your rule implementations are total, then they will always evaluate to existing instances, and thus coherence is preserved. Otherwise, we have "coherence up to `⊥`".

More precisely, the evidence for every rule application is the rule's own `Dict` term, applied to evidence for the rule's context (new wanteds for introduction rules, matched givens for derivation and simplification rules) and cast along coercions built from the given equalities. Apart from an internal, method-less marker class used for bookkeeping, the plugin never fabricates a dictionary or an equality on its own. Equalities from simplification rules are extracted from the rule's `Dict (P ~ Q)` term rather than asserted. A rule that is itself built on `unsafe*` primitives, such as the entailments in `Data.Constraint.Nat` used by `Data.Constraint.Rule.Nat`, is trusted exactly as far as those primitives are.

**What order are rules applied?** Each time the plugin is invoked, it collects the explicitly requested rules (from `Intro`, `Deriv`, and `Simpl` constraints in scope) and the default rules (annotated, imported, and not suppressed by a `NoIntro`, `NoDeriv`, or `NoSimpl` constraint). It then tries them in this order:

1. Introduction rules before derivation rules before simplification rules.
2. Within each kind, explicitly requested rules before default rules.
3. Within each of those groups, the order is unspecified (it follows the order in which GHC presents the constraints and the imported names).

The first rule that matches is applied, and the rest are not tried in that round. An introduction rule is applied to the first wanted constraint it matches. Derivation rules only fire when there are no wanted constraints, i.e. while GHC is processing givens. Because the order within a group is unspecified, be careful about what rules you annotate! If in doubt, choose opt-in over opt-out.

Do note that this plugin runs _after_ the type-checker has already tried its hardest to solve your constraints, so existing type class instances take priority over introduction rules.

Additionally, only one rule is applied at a time. Every time a rule is applied, control is given back to the type checker, which then tries to make progress with the new constraints. If the type checker gets stuck again, the plugin is invoked once more and this process repeats until the constraint is solved or no more rules can be applied.

Matching is syntactic up to the given nominal equalities, and the plugin itself never reduces a type family while matching. The constraints it receives have already been through GHC's solver: [`runTcPluginsGiven`](https://github.com/ghc/ghc/blob/ghc-9.10.3/compiler/GHC/Tc/Solver/Solve.hs) takes the inert givens, and `runTcPluginsWanted` takes the rewritten, zonked wanteds left after GHC has attempted to solve them. This means synonyms have been expanded and reducible type-family applications have generally been reduced, but it is not a full normalisation pass. Stuck families remain stuck, irreducible constraints remain irreducible, and GHC does not promise a stable canonical form to plugins across releases or contexts.

Rule patterns are not run through that same canonicalisation; they are matched as written. A rule written with a reducible family application can therefore retain a shape that the wanted no longer has. For example, `m <=? n` reaches the plugin as `OrdCond (CmpNat m n) 'True 'True 'False`, while a pattern written with `(<=?)` may still contain `Compare`. The default `ordCond` rule therefore states its goal as `KnownBool (OrdCond o b c d)`, and the default `cmpNat` rule states its goal as `KnownOrdering (CmpNat m n)`; together they solve the expanded constraint in two applications.

As a rule of thumb, write each pattern in the normal form that GHC's solver will have produced for the intended constraint, rather than in terms of a synonym or a reducible family abbreviation. This is what the shipped rules do.

**Do default rules ever depend on other default rules?** Yes, and since the dependency is one of name scope, the rule depended on has to be importable from the same place for the first one to be usable. `ifNat` in `Data.Constraint.Rule.Nat` rewrites `KnownNat (If b m n)` into `If b (KnownNat m) (KnownNat n)`, which is a type-level `If` over constraints that only `ifConstraint` in `Data.Constraint.Rule.Bool` discharges. A module that imports `Nat` but not `Bool` would therefore get a rewrite that leads nowhere, so `Nat` re-exports `ifConstraint` along with the `KnownBool` class the premise names. The `Nat/IfNatOnly` fixture fails if that ever stops holding.

**Is termination guaranteed?** Not at all! If you have a rule that continuously generates larger and larger constraints, e.g.

```
{-# ANN plusZero Intro #-}
plusZero ∷ KnownNat (n + 1) ⇒ Dict (KnownNat n)
plusZero = ...
```

then type checking can absolutely loop forever. However, non-termination is not guaranteed either in these cases since GHC takes over in between every rule application and might shrink or solve all the remaining constraints.

Derivation and simplification rules are more constrained than introduction rules. Each time one of them fires, the plugin records the exact constraint it added. In the scope where that record is visible, the plugin never adds the same constraint again. Such rules therefore cannot loop by re-deriving the same fact, which is why a commutativity rule stops after two applications. They can still loop if they generate infinitely many _distinct_ constraints. For example, if `F` is a type family that does not reduce, a simplification rule `Dict (x ~ F x)` matches every subterm of the right kind, including the `F x` it just introduced. Introduction rules have no such record. The plugin itself imposes no bound on the number of rule applications.

# Comparison with Related Work

| Approach | What it extends | Who vouches for new facts | How it is enabled |
| --- | --- | --- | --- |
| `QuantifiedConstraints` | local instances in a context | the caller, who passes evidence | GHC extension |
| CHR / OutsideIn(X) | the constraint domain _X_ | the domain's solver | built into the type checker |
| `typelevel-rewrite-rules` | type equalities | nobody (rules are unchecked) | per-module plugin option |
| `constraints` | nothing (manual proofs) | the programmer's `Dict` / `:-` terms | explicit `\\` at each use site |
| `ghc-typelits-*`, `thoralf` | one fixed theory | the plugin (or SMT solver) | per-module plugin |
| `constraint-rules` | classes, families, and equalities | the rule's `Dict` term | annotations, or `Intro`/`Deriv`/`Simpl` constraints |

**`QuantifiedConstraints`** ([Bottu et al., Haskell '17](https://doi.org/10.1145/3122955.3122967)) lets a context contain local axioms such as `∀ a. Eq a ⇒ Eq (f a)`, which GHC's own solver then uses like local instances. It is fully specified and needs no plugin, but every caller must supply evidence for the axiom, and the head of a quantified constraint is subject to the same restrictions as an instance head. In particular, it cannot mention type families, so `∀ m n. (KnownNat m, KnownNat n) ⇒ KnownNat (m + n)` is rejected. Quantified constraints also cannot add new givens (beyond superclasses) or new equalities. By contrast, rules in this package are ordinary top-level values whose heads may contain type families. Requesting a rule with an `Intro`, `Deriv`, or `Simpl` constraint costs callers nothing because those constraints have trivial instances. Rules are only consulted after GHC's own solver is stuck, so they never compete with instances or quantified constraints.

**CHR and OutsideIn(X).** OutsideIn(X) ([Vytiniotis et al., JFP 2011](https://doi.org/10.1017/S0956796811000098)) parameterizes GHC's inference algorithm by a constraint domain _X_, and type checker plugins are the practical way to extend _X_. This package is such an extension, but the new axioms are written as Haskell terms with proofs rather than as solver code. The three rule kinds correspond to familiar Constraint Handling Rule (CHR) forms: introduction rules are simplification rules on wanteds (the CHR reading of instance declarations), derivation rules are propagation rules on givens (the CHR reading of superclasses), and simplification rules propagate an equality instead of replacing a constraint. Unlike a CHR system, the plugin fires one rule per solver round and interleaves with GHC rather than running rules to exhaustion. It also performs no confluence or termination analysis, and every firing carries evidence.

**[typelevel-rewrite-rules](https://hackage.haskell.org/package/typelevel-rewrite-rules)** states rewrite rules as equality constraint synonyms (e.g. `type RightIdentity n = (n + 'Z) ~ n`) and rewrites constraints to a normal form. Its rules carry no proof, so an invalid rule such as `(n + 'Z) ~ 'Z` breaks the type system, and rules whose right-hand side matches their left-hand side, such as commutativity, loop. Simplification rules here must be implemented as `Dict (P ~ Q)` terms. They add equalities instead of rewriting in place and never add the same equality twice in a given scope (see the termination answer below), so commutativity terminates. The trade-off is that large associativity and commutativity rule sets grow the set of givens instead of converging on a normal form.

**[constraints](https://hackage.haskell.org/package/constraints)** provides `Dict`, entailment `(:-)`, and `(\\)` for applying entailments by hand, e.g. `Dict \\ Nat.plusNat @5 @n`. This package uses the same style of evidence and automates its application: the plugin finds the instantiation by matching and inserts the proof itself. The default rules in `Data.Constraint.Rule.Nat` are literally the entailments of `Data.Constraint.Nat` (`plusNat = evidence (Nat.plusNat @m @n)`), so they are exactly as trustworthy as those proofs.

**Domain-specific plugins** such as [ghc-typelits-natnormalise](https://hackage.haskell.org/package/ghc-typelits-natnormalise), [ghc-typelits-knownnat](https://hackage.haskell.org/package/ghc-typelits-knownnat), and [thoralf](https://github.com/bgamari/the-thoralf-plugin) ([Otwani and Eisenberg, Haskell '18](https://doi.org/10.1145/3242744.3242754)) implement a decision procedure for one fixed theory: normalizing natural number arithmetic, or translating equalities to an SMT solver. Within their domain they are far more complete and scalable than a hand-written rule set. However, the equalities they discharge are asserted by the plugin, so soundness rests on the plugin's implementation (and, for `thoralf`, on the SMT encoding and solver). This package is open-ended instead: it works for any class or type family, and soundness rests on the rule implementations you write. It offers no decision procedure, so it only solves what your rules can derive.
