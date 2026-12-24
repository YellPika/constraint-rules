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

The first rule that matches is applied, and the rest are not tried in that round. An introduction rule is applied to the first wanted constraint it matches. Derivation rules fire when there are wanted constraints, introducing the derived fact as a given scoped to those wanteds, so it does not leak into enclosing or sibling scopes. Because the order within a group is unspecified, be careful about what rules you annotate! If in doubt, choose opt-in over opt-out.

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
