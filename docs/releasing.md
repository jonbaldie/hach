# Patch releases

For the first release after 0.1.26, publish the [settings migration notice](../README.md#configuration) in the release notes before publishing the Homebrew update. Call out both native permission rules and managed `/goal` policy: users and administrators must provision the new files before upgrading.

Bump `version` in `hach.cabal`, land the tested PR, and tag its verified merge commit. For example, Cabal `0.1.20.0` accepts tag `v0.1.20`. Push the tag to `origin` to start Release. The tag check and tap configuration check run before the three native builds.

The `Publish Homebrew Formula` job checks out `jonbaldie/homebrew-tap` using the Hach Actions secret `HOMEBREW_TAP_DEPLOY_KEY`. Its public half is a **write-enabled deploy key on that tap only**. To rotate it, add a fresh key pair the same way, replace the secret, verify publication, then revoke the old key. Do not use a maintainer’s GitHub login token.

If the tap job fails after the GitHub release exists, fix the cause and rerun **failed jobs**, not the whole workflow. This retries the tap update from the published checksums without rebuilding archives or creating the release again. Confirm all three archives match `checksums.txt`, the tap formula uses those hashes, and `brew test jonbaldie/tap/hach` passes for the new version.
