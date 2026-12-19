set -euo pipefail
unset GHCRTS
variant=$1
cd /tmp
docker buildx du --builder "$B" > "$A/$variant-empty.log"
test ! -s "$A/$variant-empty.log" || cat "$A/$variant-empty.log"
start=$(date +%s)
docker buildx build --builder "$B" --load --progress=plain -f dev.Dockerfile -t "hach:sandbox-$variant-8bacd94" - < "$A/$variant.tar" > "$A/$variant-build.log" 2>&1
end=$(date +%s)
echo "Build and export took $((end-start)) seconds" |tee "$A/$variant-time.log"
docker image inspect "hach:sandbox-$variant-8bacd94" --format '{{.Size}} {{.Id}}' |tee -a "$A/$variant-time.log"
docker run --rm --cpus=2 --memory=2g --network none "hach:sandbox-$variant-8bacd94" bash -ec 'id; pwd; test ! -d .git; ghc --numeric-version; cabal --numeric-version; cabal build all -j2 --offline; GHCRTS=-N2 "$(cabal list-bin exe:hach --offline)" --version; GHCRTS=-N2 hach --version' |tee "$A/$variant-test.log"
