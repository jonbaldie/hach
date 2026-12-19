# Hach development shell from source only

Both cold builds started with an empty BuildKit cache. A Git archive was the entire build context. The builder could reach the internet. No host directory, Haskell installation or API key was supplied to the image. I ran the checks on Linux ARM64 under OrbStack with 2 CPUs and 2 GiB.

[Observed results](results.txt) include one complete build and export per version. Network speeds vary. The old image built successfully but its CLI was absent from PATH.

To isolate compilation, I timed the offline build layer three times per profile. Both use a symlink to the compiled executable and check its version. Each layer compiled 105 Haskell modules. The first sample came from the initial build. For the next two, the harness forced the compilation step to run again by adding a unique shell no-op. It kept dependencies cached and excluded export time. The sample groups ran sequentially. The host also ran the optimized macOS suite during the final cold build. The control used the original sources with the PATH fix. The final image also combines the two adjacent dim header widgets to keep the same styled frames across optimization levels. An intermediate build with just the profile change took 41.1, 42.2 and 42.7 seconds but failed two frame tests. The tests and snapshots stayed unchanged.

## Reproduce the measurements

Use a clean Hach checkout containing this change. Save this directory outside the checkout, then set A to its absolute path. Run the following from the checkout with Python 3, Docker Buildx and Git.

```sh
export A
git archive 8bacd9499156930e969a9ea6d609e91e9fd07a7d > "$A/before.tar"
git archive HEAD > "$A/final.tar"
python3 - <<'PYTHON'
from pathlib import Path
import io, os, tarfile
root = Path(os.environ['A'])
with tarfile.open(root/'before.tar') as src, tarfile.open(root/'path.tar','w') as dst:
    for entry in src:
        data = src.extractfile(entry) if entry.isfile() else None
        if entry.name == 'dev.Dockerfile':
            recipe = (root/'path.Dockerfile').read_bytes()
            entry.size, data = len(recipe), io.BytesIO(recipe)
        dst.addfile(entry, data)
PYTHON
for profile in path final; do
  export B="hach-check-$profile"
  docker buildx create --driver docker-container --name "$B" \
    --driver-opt cpu-quota=200000,cpu-period=100000,memory=2g --bootstrap
  bash "$A/cold.sh" "$profile"
  python3 "$A/measure.py" "$profile"
  docker buildx rm "$B"
done
```

Use fresh builder names. Each build loads a local image. The regular development quickstart needs only Docker with BuildKit, source files and internet access.
