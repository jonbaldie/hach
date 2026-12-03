#!/usr/bin/env bash
set -euo pipefail
tag=$1
migration="Upgrading from 0.1.26 or earlier? [Move your Hach permission rules, hooks and managed /goal policy before installing](https://github.com/jonbaldie/hach/blob/$tag/README.md#configuration)."
if ! metadata=$(gh release view "$tag" --json isDraft,isPrerelease,assets,body); then
  gh release create "$tag" --verify-tag --title "hach ${tag#v}" --generate-notes --notes "$migration" hach_*.tar.gz checksums.txt
  exit 0
fi

# Recover an interrupted publish without changing an existing public release.
jq -e '.isDraft == false and .isPrerelease == false' <<< "$metadata" >/dev/null
jq -e --arg notice "$migration" '(.body // "") | contains($notice)' <<< "$metadata" >/dev/null || {
  echo "Existing release must include the migration notice before publishing Homebrew: $migration" >&2
  exit 1
}
expected=$(printf '%s\n' checksums.txt hach_*.tar.gz | LC_ALL=C sort)
published=$(jq -r '.assets[].name' <<< "$metadata" | LC_ALL=C sort)
[[ "$expected" == "$published" ]] || { echo 'Existing release asset list differs' >&2; exit 1; }
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
gh release download "$tag" --dir "$tmp"
cmp checksums.txt "$tmp/checksums.txt"
(cd "$tmp" && shasum -a 256 -c checksums.txt)
