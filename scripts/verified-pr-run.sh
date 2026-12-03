#!/usr/bin/env bash
# Print the successful same-repository PR run that exercised this exact tree.
set -eu -o pipefail
tree=$(git rev-parse 'HEAD^{tree}')
repo="repos/$GITHUB_REPOSITORY"
head=$(gh api "$repo/commits/$GITHUB_SHA/pulls" --jq ".[] | select(.merged_at != null and .merge_commit_sha == \"$GITHUB_SHA\") | .head.sha")
[[ -n "$head" ]] || exit 0
runs=$(gh api "$repo/actions/artifacts?name=pr-tree-$tree&per_page=10" --jq \
  ".artifacts[] | select(.expired == false and .workflow_run.head_repository_id == .workflow_run.repository_id and .workflow_run.head_sha == \"$head\") | .workflow_run.id")
for id in $runs; do
  passed=$(gh api "$repo/actions/runs/$id" --jq \
     '(.path | split("@")[0]) == ".github/workflows/ci.yml" and .event == "pull_request" and .conclusion == "success"')
  if [[ "$passed" == true ]]; then
    echo "$id"
    break
  fi
done
