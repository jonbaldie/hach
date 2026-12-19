All development work on `jonbaldie/hach` must use the public Hach interface that users interact with; file any problems or bugs encountered in the project’s configured issue tracker (see `docs/agents/issue-tracker.md`).

## Definition of Done

1. Compile `exe:hach` from the revision being landed for the host OS and architecture, then install that executable on the host's normal `PATH`.
2. From outside the checkout in a fresh shell, resolve `hach` and verify that the installed file matches the build (for example, compare SHA-256 hashes).
3. Run a public CLI or TUI smoke test through that `hach` command. Record the revision, host platform, resolved path, and observed result before declaring the work done.

## Regression gates

| Observable contract | Enforcement |
| --- | --- |
| For providers with Hach-managed compaction, `/compact` rebuilds history from the last four visible transcript items (including notices such as `/cost`) when more than four are visible, and leaves model history alone at four or fewer. | `compactVisibleConversation` uses one selection for both views. `python3 scripts/test-autocompact-tui.py "$(cabal list-bin exe:hach)"` inspects the follow-up request. |
| Compaction may fill an evicted reply between provider turns, never inside a single provider message. | `Hach.WireTurn` supplies boundaries to both consumers. `python3 scripts/repro-goal-interrupt.py "$(cabal list-bin exe:hach)"` compares outgoing resumed messages with compaction on and off. |
| `wideGlyphs` in `src/Hach/TUI/UI.hs` lists only Unicode `East_Asian_Width` `W`/`F` glyphs (never 1-column glyphs like `⏺` U+23FA) and omits none used in `UI.hs`. | `python3 scripts/check-wide-glyphs.py` (runs in CI `scripts` job on `src/Hach/TUI/UI.hs` changes) and `Hach.TUILayoutSpec`. |
| Production code in `src/` and `app/` never uses bare `try`/`catch`/`handle` on `SomeException` (swallows `AsyncCancelled`); use `Hach.Exception.trySync`. | `python3 scripts/check-sync-exceptions.py` (runs in CI `scripts` job on `src/` and `app/` changes). |
| Every production function, method, and parameterized local helper in `src/` and `app/` stays at CC <= 10 and NPath <= 200. | `runghc -package=ghc scripts/check-complexity.hs`; in CI, `scripts/ci_hspec.py` selects `Hach.ComplexitySpec` on `src/` or `app/` `.hs` changes and `scripts/ci_plan.py` runs it via `cabal test hach:test:hach-test --test-show-details=always`. |
| TUI turns persist incrementally, `/clear` rotates to a fresh session id, failed startups write no empty session, and tool outcomes round-trip via `ToolOutcomeMsg` (`hach_tool_status`). | `ToolOutcomeMsg`, `TuiSessionSlot`, `rtPersistSession`, and `env -u GHCRTS cabal test hach:test:hach-test` (`InferenceTuiSpec`, `InferenceCliSpec`, `SessionsSpec`, `TUISpec`). |

## Agent skills

### Coding standards

Read [`CODING_STANDARDS.md`](CODING_STANDARDS.md) before writing, refactoring, or reviewing Haskell in `src/`, `app/`, or `test/`. Covers functional-pearl design, CC/NPath ceilings, total domain ADTs, async-exception/resource boundaries, comment discipline, and golden/digital-twin verification.

### Issue tracker

Issues are tracked in GitHub Issues. See `docs/agents/issue-tracker.md`.

### Triage labels

Uses the default triage-label vocabulary. See `docs/agents/triage-labels.md`.

### Domain docs

Uses a single-context layout. See `docs/agents/domain.md`.

## Live API testing

For exploratory and other testing, agents have standing permission to make billable calls with the user's real OpenRouter API key using `openai/gpt-5.6-luna` or `meta/muse-glimmer-30b`, without further confirmation. Set reasoning effort to `high` or above.

## Local verification and resource limits

Fleet shares an 8-core macOS host with other repositories. Run only one Hach test or fuzz campaign at a time. The standard test command is `cabal test hach:test:hach-test --test-show-details=always`.

The `hach` and `hach-integration-test` executables use the threaded RTS and default to `-N`. Set `GHCRTS=-N2` when you run those executables locally to limit them to two capabilities. Do not export `GHCRTS=-N2` for `hach-test` unless that test suite is first built with `-threaded`; the current test binary rejects `-N2`.

Limit local Hach containers to two CPUs and 2 GiB of memory. [Build the development image](README.md#develop-hach-in-docker) from a clean checkout with Docker and internet access. To keep edits in the checkout, start the shell with the repository mounted.

```bash
docker run --cpus=2 --memory=2g -it --rm -v "$(pwd)":/workspace hach:dev
```
