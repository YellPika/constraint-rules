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

  Whenever `C` appears as a wanted constraint, it is replaced by the set of constraints `C₁, ..., Cₙ`.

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

A rule's quantified type variables can be supplied at the quote as typed brackets; the rule's goal is instantiated before matching, so `plusNat`'s `m + n` becomes `5 + n`:

```haskell
example ∷ KnownNat n ⇒ Dict (KnownNat (5 + n))
example = withIntro $(spec 'plusNat [t| (5 ∷ Nat) |]) Dict -- Works!
```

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

Locally introduced `ignoreIntro` and `ignoreDeriv` suppress default rules of their kind: introduction rules need a wanted constraint, and derivation rules introduce their facts as givens scoped to the wanted constraints that need them, so both are handled once the body's local `Ignore` constraint is in the givens. A locally introduced `ignoreSimpl` suppresses simplification of a wanted, but its no-wanted path can rewrite a given inherited from an enclosing scope, which is then already rewritten inside the body.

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

## Q & A

See [Q & A](doc/qa.md).

## Comparison with Related Work

See [Comparison with Related Work](doc/related-work.md).
