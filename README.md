# Hach development image checks

The rolling image resolved GHC 9.12.4 and base 4.21.2.0. The freeze requires base 4.21.0.0. Only the repaired images were timed.

| Recipe | What changed | Evidence |
| --- | --- | --- |
| `volume` | The control has the pinned toolchain, Tini and a Linux build volume. It copies the entire checkout before compilation. | [Paired runs](results.txt) |
| `layers` | The project compiles offline before the last copy. Only Cabal inputs precede compilation. | [Paired runs](results.txt) |
| `nonroot` | The final image also builds and runs as the hach user. | [Final runs and tests](final.txt) |

The paired builds used a fresh README marker for each pair and ran the control first. After changing the user, I ran a separate series of five new README edits. All three recipes used the same tracked project files and a warm OrbStack Linux ARM64 BuildKit builder with 2 CPUs and 2 GiB. Times exclude image export. A module counts once per GHC compilation event. The second and third recipes both reused the compilation layer on every edit. The timing difference between them does not establish a benefit from changing users.

## Repeat

Save this evidence directory outside a clean Hach checkout at cdfb9b5689e1970b0d7bff8f496a95f62e7a3aba. Set E to the evidence directory and B to a dedicated Buildx builder with the limits above. Run from Hach.

```sh
export B
python3 "$E/bench.py" same 1 volume layers
python3 "$E/bench.py" docs 5 volume layers
python3 "$E/bench.py" same 1 nonroot
python3 "$E/bench.py" docs 5 nonroot
docker buildx build --builder "$B" --load -f "$E/nonroot" -t hach:dev .
bash "$E/smoke.sh" hach:dev
bash "$E/smoke.sh" hach:dev -v "$PWD:/workspace"
docker run --cpus=2 --memory=2g --network none --rm hach:dev cabal test hach:test:hach-test --offline -j2 --test-show-details=always
```

## Checks on the final image

- Docker build checks reported no warnings. The offline build was up to date. Hach reported 0.1.48.0 and ran a workspace command.
- The two read-only TodoWrite tests failed as root. Both passed with UID 1000. The full suite leaves one ownership test pending because it requires root.
- CLI and core tests passed offline in both cases. A mounted test edit recompiled only test/Spec.hs. The host build marker was hidden inside the container and intact outside it.
- The rebuilt image contained a new README marker. The offline build was still up to date.
- Both AMD64 toolchain archive checksums matched. Runtime tests covered ARM64 only.
