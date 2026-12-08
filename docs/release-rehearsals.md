# Release rehearsals

Dispatch `Release` with `rehearsal=true` on a branch to build the three native archives without publishing a release or accessing the tap. An explicit rehearsal on `main` can save caches after the archive and Linux compatibility checks pass. Other branches can restore but not save. Dispatching a tag with `rehearsal=true` is rejected.

| Cache policy | Compiler | Cabal store | Can save on `main` |
| --- | --- | --- | --- |
| `warm` (default) | Restore | Restore | Both |
| `toolchain` | Restore | Fresh | Compiler |
| `cold` | Isolated miss, even on retry | Isolated miss, even on retry | Neither |
| `control` | No restore | Fresh | Neither |

For example: `gh workflow run release.yml --ref main -f rehearsal=true -f cache_policy=warm`.

The compiler cache uses the CI key and path, which include the runner OS family, image ABI, architecture, and pinned GHC version. The dependency store is release-specific and exact-match. Its key also includes the Cabal version, optimization flag, and manifest and frozen project inputs. Only the value of the local package version is ignored. Cabal still resolves dependencies against the frozen project and builds Hach from the checked-out source. The build directory and executable are not cached.

For a cross-ref check, record a successful warm run on `main`, then dispatch a warm rehearsal on a separate branch at the same commit. Record the exact keys and hit states for both Macs. A branch rehearsal can confirm default-branch visibility, but verify the tag's cache read separately on the next authorized release.

Alternate the order of matched trials at the same commit. Keep warm and cold results separate. `control` isolates the cache effect with the same pinned tools and build workload; it is not the historical workflow. Compare against an equivalently non-publishing trunk rehearsal for the end-to-end target. Include all queue and retry time, check all three downloaded archives, and record time through the last valid build and archive readback. Do not infer a release speedup from one runner or a green check.
