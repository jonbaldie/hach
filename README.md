# Hach development image checks

The old image resolved GHC 9.12.4 and base 4.21.2.0. The freeze requires base 4.21.0.0. Only the repaired images were timed.

The control in `volume` already has the fixed toolchain, Tini and a Linux build volume. It copies the whole checkout before compilation. The candidate in `layers` compiles offline before copying the rest. Both used the same tracked inputs, a warm OrbStack Linux ARM64 BuildKit builder with 2 CPUs and 2 GiB, and one new README marker per pair. Each control ran first. Times exclude image export. A module counts once per GHC compilation event. The full samples are in [results.txt](results.txt).

## Repeat

Save this evidence directory outside a clean Hach checkout at cdfb9b5689e1970b0d7bff8f496a95f62e7a3aba. Set E to the evidence directory and B to a dedicated Buildx builder with the limits above. Run from Hach.

```sh
export B
python3 "$E/bench.py" same 1 volume layers
python3 "$E/bench.py" docs 5 volume layers
docker buildx build --builder "$B" --load -f "$E/layers" -t hach:dev .
bash "$E/smoke.sh" hach:dev
bash "$E/smoke.sh" hach:dev -v "$PWD:/workspace"
```

## Separate checks on loaded images

- Docker build checks reported no warnings. The offline build was up to date. Hach reported 0.1.48.0 and ran a workspace command.
- CLI and core tests passed offline in both cases. A mounted test edit recompiled only test/Spec.hs. The host build marker was hidden inside the container and intact outside it.
- The rebuilt image contained the new README marker. The offline build was still up to date.
- Both AMD64 toolchain archive checksums matched. Runtime tests covered ARM64 only.
