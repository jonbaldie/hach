# Coding Standards

Production Haskell in `src/` and `app/` follows idiomatic, functional-pearl design. Every rule below applies to new code, refactors, and reviews. Use the domain vocabulary in [`GLOSSARY.md`](GLOSSARY.md) across modules, types, tests, and user-facing messages.

## 1. Deep Interfaces and Functional-Pearl Design

- **Deepen modules.** Keep public module surfaces small and stable while encapsulating parsing, validation, and policy mechanics inside focused internal helpers.
- **Prefer declarative specifications over branching chains.** Express flag parsing, slash commands, keybindings, permission precedence, and wire projections through lookup tables, `First`/`Monoid` composition, and `unfoldr` pipelines rather than deeply nested `if`/`case` cascades.
- **Separate pure cores from IO shells.** Keep policy decisions, formatting, state transitions, and protocol decoding pure; push filesystem, network, process, and terminal IO to thin boundary layers.
- **Subtract before adding.** Unify duplicated state transitions and validation paths into one authoritative helper (for example, shared session reset or unified flag metadata) before introducing new code.

## 2. Complexity Ceilings (CI-Enforced)

Every production function, class method, instance method, and parameterized local helper in `src/` and `app/` must stay within both ceilings:

- **Cyclomatic complexity (CC) <= 10**
- **NPath complexity <= 200**

Enforcement:

- Run `runghc -package=ghc scripts/check-complexity.hs` directly, or run `Hach.ComplexitySpec` inside `cabal test hach:test:hach-test`.
- `scripts/ci_hspec.py` selects `Hach.ComplexitySpec` whenever production `.hs` files in `src/` or `app/` change, and `scripts/ci_plan.py` runs selected specs through `cabal test hach:test:hach-test --test-show-details=always`.
- Decompose by domain responsibility rather than mechanical line-splitting. Keep Template Haskell splices, arrow `proc` syntax, and complexity-checker exemptions out of production code; the checker fails visibly on unsupported syntax.

## 3. Total Domain Modeling and Type Discipline

- **Group large sums into total domain sub-ADTs.** When a flat sum type grows past a clean single-handler size (such as `AgentF`, `AgentEvent`, or `TuiAction`), partition it into domain sub-ADTs and expose bundled bidirectional `PatternSynonyms` and `{-# COMPLETE ... #-}` pragmas (plus exact delegating `Show` instances for types that expose `Show`, such as `AgentEvent` and `TuiAction`) so GHC enforces exhaustiveness while each domain handler stays at CC <= 10 under the complexity checker.
- **Make invariants structural.** Encode validated inputs, capability checks, and explicit decision outcomes in domain newtypes and sum types (such as `ValidatedWorkspacePath`, `StepEvidence`, `RetryDecision`, `StreamStep`, and `GrepTarget`) instead of passing raw strings, booleans, or tuples.
- **Keep pattern matching total on closed ADTs.** Enumerate constructors explicitly so adding a new variant triggers a compiler warning everywhere it must be handled; replace wildcard fallthroughs, silent `asum` drops, and runtime `error` fallbacks with exhaustive matches.
- **Zero GHC warnings.** All production modules in `src/` and `app/` must compile cleanly under the `hach.cabal` warning flags (`-Wall -Wcompat -Wincomplete-record-updates -Wincomplete-uni-patterns -Wredundant-constraints`) with no incomplete patterns, shadowed bindings, unused imports, or redundant constraints.

## 4. Boundaries, Resources, and Async-Exception Safety

- **Validate once at the boundary.** Parse bounded numeric inputs in a single pass, probe filesystem targets once (`GrepTarget`), and enforce explicit allowlists (such as `ModeAcceptEdits`) at the policy boundary.
- **Preserve async exceptions.** Use `Hach.Exception.trySync` for synchronous exception handling in `src/` and `app/` so `AsyncCancelled` propagates cleanly (`scripts/check-sync-exceptions.py` flags line-level bare `try`/`catch`/`handle` patterns on `SomeException`).
- **Bracket full lifecycles.** Wrap callback registration, subprocesses, sockets, and temporary resources in `bracket` covering both execution and finalization (for example, `withTurnCallbacks` around both prompt execution and `finalizeTurnResult`).
- **Avoid lazy-IO and exec races.** Use strict reads (`System.IO.readFile'`) before deleting or closing files inside a `bracket`, and create temporary executables with `O_CLOEXEC` to avoid Linux `ETXTBSY` races under concurrent test execution.

## 5. Clarity and Comments

- **Let types and names carry intent.** Remove comments that restate what a signature or function body already expresses.
- **Fix workarounds rather than documenting them.** When a block needs a comment to apologize for fragile invariants, index arithmetic, or partial data, refactor the type or helper so the invariant holds by construction.
- **Keep comments only for non-obvious external contracts.** Retain brief comments only when capturing an external protocol quirk, OS/GHC constraint, or non-local invariant that the code cannot express directly.

## 6. Testing and Verification

- **Pin observable contracts with golden tests.** Cover CLI flag/help matrices, permission rules, wire formats, TUI frames, and error outputs in `test/Hach/GoldenSpec.hs` with explicit UTF-8 I/O, deterministic terminal glyph widths, and opt-in regeneration (`HACH_UPDATE_GOLDEN=1`).
- **Test boundaries with digital twins.** Exercise live loopback HTTP, chunked SSE, pipe-peer ACP transports, and pure `Free Monad Core` worlds in `test/Hach/DigitalTwinSpec.hs` to verify end-to-end wire requests, streaming failures, and tool-result forwarding rather than mock-only assertions.
- **Keep concurrency tests bounded and deterministic.** Assert explicit timeouts on synchronization barriers and bound worker teardown so regressions fail quickly instead of hanging CI.
- **Pre-landing verification bar.** Every production change must pass:
  1. `runghc -package=ghc scripts/check-complexity.hs` (0 violations across `src/` and `app/`).
  2. `env -u GHCRTS cabal test hach:test:hach-test` (including `Hach.ComplexitySpec`, `Hach.GoldenSpec`, and `Hach.DigitalTwinSpec`).
  3. `python3 scripts/check-sync-exceptions.py`, `python3 scripts/check-wide-glyphs.py`, and HLint on `app src test test-integration` with 0 errors (matching CI's `fail-on: error`).
  4. Leave `cabal.project.freeze` untouched unless deliberately updating dependencies.
