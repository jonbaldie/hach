# Patch releases

Release publication prepends a [settings migration notice](../README.md#configuration) for users upgrading from 0.1.26 or earlier. If a retry finds an existing release without the notice, add the printed notice to its release notes and rerun the failed job.

Bump `version` in `hach.cabal`, land the tested PR, and tag its verified merge commit. For example, Cabal `0.1.20.0` accepts tag `v0.1.20`. Push the tag to `origin` to start Release.

Use a **write-enabled deploy key on the Homebrew tap only** for `HOMEBREW_TAP_DEPLOY_KEY`. To rotate it, add a fresh key pair the same way, replace the secret, verify publication, then revoke the old key. Do not use a maintainer’s GitHub login token.

If the tap job fails after the GitHub release exists, fix the cause and rerun **failed jobs**, not the whole workflow. This retries the tap update from the published checksums without rebuilding archives or creating the release again. Confirm all three archives match `checksums.txt`, the tap formula uses those hashes, and `brew test jonbaldie/tap/hach` passes for the new version.
