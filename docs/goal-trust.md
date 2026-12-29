# Workspace trust and hook policy

Hach checks workspace trust before it runs `/goal`, before it applies configuration that a repository could use to run commands or redirect your API keys, and before a workspace-owned slash skill expands an embedded `!command`. One saved approval covers all three. Hach does not use Pi's trust store.

## Configuration that needs approval

Until you approve a workspace, Hach ignores these values and prints a warning to stderr that names them:

- `hooks`, `permission_mode`, `allow` and `ask` entries in `permission_rules`, `working_directories`, `llm_provider`, `llm_base_url`, and `critic.provider` in `.hach/settings.json` and `.hach/settings.local.json`
- `HACH_PROVIDER`, `OPENAI_BASE_URL`, and `HACH_CRITIC_PROVIDER` in the workspace's `.env`

Project `deny` rules still apply, and approval does not change how Hach treats other project settings. Command-line flags, shell environment variables, and `~/.config/hach/settings.json` do not need approval. The settings files must still be valid: a value Hach cannot parse stops startup even in an unapproved workspace.

To apply the ignored values, review the files, approve the workspace, and restart Hach. If you approve in the `/goal` prompt, a goal evaluator that uses a different provider reads the workspace's `.env` endpoint straight away. If `HACH_GOAL_TRUST` denies the workspace, change that variable instead.

An unapproved workspace's slash skill cannot run shell content silently. Interactive Hach asks for command approval before each embedded command; headless modes require an explicitly approved permission mode or rule, and launcher denial remains final. Approved workspace skills and user/global skills retain their existing command expansion behavior.

## Approve a workspace

When you enter `/goal <condition>` in an idle interactive session, Hach prompts if the workspace needs saved approval. Review the configuration in the directory shown. Press **y** to save approval and continue with the goal you entered. Press **n** or **Esc** to decline and stay in the session. The prompt cannot override a launcher denial or hook restrictions.

For headless use, review the workspace configuration, then run `hach goal trust` from a trusted shell in that directory before starting Hach.

Saved approval covers the exact canonical directory. Child directories, sibling directories, and linked worktrees need their own approval if their resources require it. A symlink to an approved directory resolves to the same workspace. If both the current directory and the launch directory need approval, Hach prompts for each one. Declining the second prompt does not undo the first approval.

To remove saved approval, run `hach goal untrust` from the same directory. Both commands run before loading project configuration or contacting the model provider. Hach stores the approval in a private `~/.hach-goal-trust` directory outside the workspace and Git checkouts. It uses the launching process's absolute `HOME` and rejects symlinked or insecure storage. Approval covers later changes to the workspace's configuration, so review them when you pull.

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
