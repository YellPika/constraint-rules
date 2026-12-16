# Revision history for constraint-rules

## Unreleased

* Add `ref` for referring to rules in `NoIntro`, `NoDeriv`, and `NoSimpl` constraints.
* Make `NoIntro` and related constraints suppress only default rules, not explicitly requested rules.
* Emit tracing output as warnings instead of errors.
* Improve plugin diagnostics and reject rules with variables that cannot be inferred by matching.
* Warn about and skip malformed default rules instead of failing modules that import them.

## 0.2.0.0 -- 2026-12-10

* Add support for GHC 9.10.3.

## 0.1.0.0 -- YYYY-mm-dd

* Initial release.
