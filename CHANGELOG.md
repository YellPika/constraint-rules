# Revision history for constraint-rules

## Unreleased

* Fix kind-argument repair during simplification rewrites: recompute kind arguments from their dependent arguments when the parameter has a function kind, when several kind parameters depend on the same argument, or when the kind arguments on both sides are equal. Previously these rewrites could leave ill-kinded types or coercions, or fail to rewrite a kind-polymorphic class constraint at a function kind.
* Fix simplification rules with concrete (rather than type-family) patterns failing to rewrite wanted class constraints, and fix derivation rules with equality conclusions that likewise relied on GHC to rewrite concrete types through an equality given. Both now rewrite the wanted predicate directly and cast the evidence back along the rule witness.
* Add `ref` for referring to rules in `NoIntro`, `NoDeriv`, and `NoSimpl` constraints.
* Make `NoIntro` and related constraints suppress only default rules, not explicitly requested rules.
* Emit tracing output as warnings instead of errors.
* Improve plugin diagnostics and reject rules with variables that cannot be inferred by matching.
* Warn about and skip malformed default rules instead of failing modules that import them.
* Stop exporting the `knownBool` and `knownOrdering` helpers
  in "Data.Constraint.Rule.Nat": their index is chosen independently of the
  value passed to them, so `knownBool @'True False` type-checks.
* Fix the plugin aborting with an out-of-bounds index when a rule rewrote an
  under-applied type constructor, whose missing arguments left a kind argument
  without the dependent argument it is recomputed from.
* Warn on importing "Data.Constraint.Rule.Plugin.Runtime", which is internal to
  the plugin.
* Build with `-Wmissing-export-lists`, and with `-Werror` on top when the
  `dev-warnings` flag is enabled, and give the modules that lacked one an
  explicit export list. Only `plugin` remains exported from
  "Data.Constraint.Rule.Plugin"; the rule modules keep the interface they had.
* Fix malformed `Simpl` annotations on the `lengthTake` and `lengthDrop` rules
  in "Data.Constraint.Rule.Symbol": their goals are assertions, not equalities,
  so they are now annotated as `Intro` rules and no longer rejected with a
  warning.
* Prove the `ifNat` rule in "Data.Constraint.Rule.Nat" by case analysis on
  `KnownBool b` instead of `unsafeCoerce`, so its type is
  `KnownBool b ⇒ Dict (KnownNat (If b m n) ~ If b (KnownNat m) (KnownNat n))`.
  The rewrite only ever carried a goal as far as `ifConstraint` could take it,
  and that rule needs `KnownBool b` as well, so stating the premise costs no
  caller anything. Where the premise is absent the rewrite no longer fires, and
  GHC reports the unsolved goal at the expression that needs it instead of the
  plugin reporting a stuck quantified constraint against the first line of the
  module.
* Prove the `ifBool` rule in "Data.Constraint.Rule.Bool" the same way, leaving
  no `unsafeCoerce` in any exported rule. No existing golden moved: every site
  that could benefit from the rewrite already carried `KnownBool b`, since the
  rule that finishes it, `ifConstraint`, demands that too. Where the singleton
  is absent the rewrite no longer fires, and the new `Bool/IfBoolUnknownCondition`
  fixture records GHC's report in place of the plugin's.
* Re-export `ifConstraint` and `KnownBool` from "Data.Constraint.Rule.Nat", so
  that importing that module is enough for `ifNat` to work: default rules are
  collected by name scope, and `ifNat`'s rewrite ends in a shape only
  `ifConstraint` discharges. The `Nat/IfKnownBool` and `Nat/IfNatOnly` fixtures
  cover both sides of that.
* Test the `appendSymbol`, `takeSymbol`, `dropSymbol`, `drop0`, `lengthSymbol`,
  and `takeAppendDrop` rules in "Data.Constraint.Rule.Symbol", including
  `NoIntro` and `NoSimpl` suppression of them.
* Document that an annotated rule is collected only where its name is in
  scope, so an explicit import list that omits it also omits the rule.
* Add test coverage for `Deriv` rules and their explicit override of `NoDeriv`, the default
  rules in "Data.Constraint.Rule.Nat" and "Data.Constraint.Rule.Bool",
  kind-polymorphic rules with heterogeneous equalities, malformed-rule
  diagnostics, the cache that stops self-matching rules, local
  `ignoreIntro`/`ignoreSimpl` suppression, and explicit-before-default rule
  precedence. The coverage is golden rather than asserted: fixtures are
  grouped by module under `test/golden`, and each fixture lives in its own
  directory alongside its golden file. The fixture's Haskell source is compiled
  by GHC, and the golden file records the diagnostics the compiler printed and,
  for fixtures with a `main`, what the program printed. Accept new goldens with
  `ACCEPT_GOLDENS=1 cabal test` and review the diff.
* Add a general `ordCond` rule for `KnownBool (OrdCond o b c d)` and a
  `KnownOrdering` class with a `cmpNat` rule for
  `KnownOrdering (CmpNat m n)`. These replace the specialised `lessEqualNat`
  rule and solve `KnownBool (m <=? n)` in two general rule applications.

## 0.2.0.0 -- 2026-12-10

* Add support for GHC 9.10.3.

## 0.1.0.0 -- YYYY-mm-dd

* Initial release.
