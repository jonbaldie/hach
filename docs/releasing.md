# Patch releases

Release publication prepends a [settings migration notice](../README.md#configuration) for users upgrading from 0.1.26 or earlier. It links to the tagged instructions before the Homebrew formula is published. If a retry finds an existing release without the notice, add the printed notice to its release notes and rerun the failed job.

Bump `version` in `hach.cabal`, land the tested PR, and tag its verified merge commit. For example, Cabal `0.1.20.0` accepts tag `v0.1.20`. Push the tag to `origin` to start Release. The tag check and tap configuration check run before the three native builds.

The Linux release build runs on Ubuntu 24.04. Before upload, it extracts `hach` from the archive and runs `hach --version` under an emulated x86-64-v2 CPU. It also checks the ELF's declared glibc and ISA requirements. A failure blocks both GitHub and Homebrew publication. Pull requests that change the workflow, the check, or the Cabal package configuration build and verify only the Linux archive and never publish it.

The `Publish Homebrew Formula` job checks out `jonbaldie/homebrew-tap` using the Hach Actions secret `HOMEBREW_TAP_DEPLOY_KEY`. Its public half is a **write-enabled deploy key on that tap only**. To rotate it, add a fresh key pair the same way, replace the secret, verify publication, then revoke the old key. Do not use a maintainer’s GitHub login token.

If the tap job fails after the GitHub release exists, fix the cause and rerun **failed jobs**, not the whole workflow. This retries the tap update from the published checksums without rebuilding archives or creating the release again. Confirm all three archives match `checksums.txt`, the tap formula uses those hashes, and `brew test jonbaldie/tap/hach` passes for the new version.
