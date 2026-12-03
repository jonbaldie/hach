# `/goal` trust and hook policy

Hach refuses `/goal` if hook policy restricts it or if the workspace is untrusted. The check does not install Pi, read Pi's trust store, or prompt for trust. It does not change ordinary Hach hook execution, tool permissions, or settings loading.

## Approve a workspace

Review the workspace configuration first. From a trusted shell in that workspace, prefix your usual Hach launch command with `HACH_GOAL_TRUST`. Keep your provider, model, and other arguments; trust does not select an inference provider. For example, if you normally launch with just `hach`:

```sh
HACH_GOAL_TRUST="$(python3 -c 'import json, os; print(json.dumps({os.getcwd(): True}))')" hach
```

Or set the JSON directly (Python is only used above to quote the path):

```sh
HACH_GOAL_TRUST='{"/absolute/path/to/workspace":true}' hach
```

Keys must be canonical absolute directory paths (`pwd -P` shows the current one). The nearest matching directory wins. An approved parent covers its descendants; a nearer `false` denies that subtree, including directories with no special configuration. Symlinks do not transfer approval to a target outside the approved subtree. Separate checkouts, including linked worktrees, need their own approval unless they share an approved parent.

This variable comes from the launcher. A workspace's `.env`, `settings.json`, and `settings.local.json` cannot set it. Do not let an untrusted shell hook or project launcher set it for you. Unset it or remove an entry to withdraw approval.

Without an explicit decision, a workspace with no trust-requiring resources can use `/goal`. Hach scans from the current directory to the checkout root (`.git`), stopping before the user's home directory. Outside Git it scans to the home directory or filesystem root. Hach looks for ancestor `.agents/skills` directories even above the checkout root. Trust-requiring resources include settings, hooks, agents, skills, commands, rules, output styles, and `CLAUDE.md` under `.claude` or `.agents`. They also include `CLAUDE.local.md`, `.mcp.json`, and Pi resources such as `.pi/settings.json` and `.pi/extensions`. Ordinary `AGENTS.md` and Hach session data do not require approval.

## Hook restrictions

- `disableAllHooks: true` in any applicable user, project, or local settings layer blocks `/goal`. A later layer cannot undo it with `false`. Project and local settings affect the gate only after trust is established.
- Hach checks `.claude` first and then `.agents` for each layer. The user layer uses `~` as its base unless `CLAUDE_CONFIG_DIR` specifies a different base. For `/goal`, Hach also checks `$CLAUDE_CONFIG_DIR/settings.json` directly if you set the override.
- Hach checks `settings.json` and `settings.local.json` in the workspace. For `/goal`, it also checks `settings.local.json` at the checkout root if the root, `.git`, the settings directory, and the selected file all belong to the current user. In a linked worktree, Hach also checks the main checkout under the same ownership conditions if its Git metadata points back to the worktree. This does not transfer trust between checkouts.
- Only system-managed settings honor `allowManagedHooksOnly`. `true` for either it or `disableAllHooks` in the merged managed policy blocks `/goal`, even in an approved workspace. The system file is `/Library/Application Support/ClaudeCode/managed-settings.json` on macOS and `/etc/claude-code/managed-settings.json` on Linux. Non-hidden `.json` files in the sibling `managed-settings.d` directory apply after the base file. Hach sorts names case-insensitively. Use numbered prefixes to make the order explicit. A later managed boolean replaces an earlier value for that key. Ordinary settings cannot override the merged policy.
- A managed or user hook restriction takes precedence over the trust refusal. Malformed approval JSON or a selected settings or policy file that the gate cannot read or parse also blocks `/goal`.
