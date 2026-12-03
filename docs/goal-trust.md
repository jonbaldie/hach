# `/goal` trust and hook policy

Hach refuses `/goal` if hook policy restricts it or if the workspace is untrusted. The check does not install Pi, read Pi's trust store, or prompt for trust. It does not change ordinary Hach hook execution, tool permissions, or settings loading.

## Approve a workspace

Review the workspace configuration first. From a trusted shell in that workspace, run:

```sh
hach goal trust
```

Restart Hach with your usual provider, model, and other arguments. Saved approval covers the exact canonical current directory. Child directories, sibling directories, and linked worktrees need their own approval if their resources require it. A symlink to an approved directory resolves to the same workspace.

To remove saved approval, run `hach goal untrust` from the same directory. Both commands run before loading project configuration or contacting the model provider. Hach stores the approval in a private `~/.hach-goal-trust` directory outside the workspace and Git checkouts. It uses the launching process's absolute `HOME` and rejects symlinked or insecure storage. Review configuration changes before using `/goal` again.

## Launcher overrides

A trusted launcher can still set `HACH_GOAL_TRUST` as a JSON object. For example:

```sh
HACH_GOAL_TRUST='{"/absolute/path/to/workspace":true}' hach
```

Keys must be canonical absolute directory paths (`pwd -P` shows the current one). The nearest matching directory wins and takes precedence over saved approval. An approved parent covers its descendants. A nearer `false` denies that subtree, including directories with no special configuration. Symlinks do not transfer approval to a target outside the approved subtree.

This variable comes from the launcher. A workspace's `.env`, `settings.json`, and `settings.local.json` cannot set it or select the saved approval store. Unset the variable or remove the matching entry to return to the saved approval and workspace checks.

Without a launcher decision or saved approval, a workspace with no trust-requiring resources can use `/goal`. Hach scans from the current directory to the checkout root (`.git`), stopping before the user's home directory. Outside Git it scans to the home directory or filesystem root. Hach looks for ancestor `.agents/skills` directories even above the checkout root. Trust-requiring resources include project settings under `.hach`, and hooks, agents, skills, commands, rules, output styles, and `CLAUDE.md` under `.claude` or `.agents`. They also include `CLAUDE.local.md`, `.mcp.json`, and Pi resources such as `.pi/settings.json` and `.pi/extensions`. Ordinary `AGENTS.md` and Hach session data do not require approval.

## Hook restrictions

- `disableAllHooks: true` in any applicable user, project, or local settings layer blocks `/goal`. A later layer cannot undo it with `false`. Project and local settings affect the gate only after trust is established.
- Hach reads user policy from `~/.config/hach/settings.json` and project policy from `.hach`. It does not consult `.claude`, `.agents`, or `CLAUDE_CONFIG_DIR` for settings.
- Hach checks `settings.json` and `settings.local.json` in the workspace. For `/goal`, it also checks `settings.local.json` at the checkout root if the root, `.git`, the settings directory, and the selected file all belong to the current user. In a linked worktree, Hach also checks the main checkout under the same ownership conditions if its Git metadata points back to the worktree. This does not transfer trust between checkouts.
- Only system-managed settings honor `allowManagedHooksOnly`. `true` for either it or `disableAllHooks` in the merged managed policy blocks `/goal`, even in an approved workspace. Before upgrading, provision `/Library/Application Support/Hach/managed-settings.json` on macOS or `/etc/hach/managed-settings.json` on Linux and migrate any drop-ins alongside it. Use `{"disableAllHooks":true}` to block `/goal`. The old `ClaudeCode` and `/etc/claude-code` policy locations no longer apply to Hach; leave them intact for Claude. Non-hidden `.json` files in the sibling `managed-settings.d` directory apply after the base file. Hach sorts names case-insensitively. Use numbered prefixes to make the order explicit. A later managed boolean replaces an earlier value for that key. Ordinary settings cannot override the merged policy.
- A managed or user hook restriction takes precedence over the trust refusal. Malformed launcher approval JSON, unsafe saved approval storage when needed, or a selected settings or policy file that the gate cannot read or parse also blocks `/goal`.
