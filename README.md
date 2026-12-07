# Hach

Ask questions about your code from the terminal. Hach can read your project, explain how it works, and help you change it.

## Try it in a project

1. **Install Hach** with [Homebrew](https://brew.sh/) on macOS or x86-64 Linux. If you’re upgrading from 0.1.26 or earlier, [move your settings first](docs/running-hach.md#migrate-settings-from-0126-or-earlier).

   ```sh
   brew install jonbaldie/tap/hach
   ```

   No Homebrew? [Install from a release, build from source, or use Docker](docs/running-hach.md#install-on-linux-x86-64).

2. **Sign in.** [Get an OpenRouter API key](https://openrouter.ai/settings/keys), then paste it when Hach asks. This lets you try a free model without choosing one. If you already have ChatGPT, Grok, Antigravity, or a local model, [use that instead](docs/running-hach.md#use-your-own-provider).

   ```sh
   hach auth login openrouter
   ```

3. **Open a terminal in your project directory** and ask your first question. Choose a project whose code you can share with OpenRouter.

   ```sh
   hach --provider openrouter --model openrouter/free "How do I run this project?"
   ```

Read the answer, then type a follow-up in the same window. By default, Hach asks before editing a file or running a shell command. Type `/quit` to leave.

## Configuration

[Save your preferred model](docs/running-hach.md#save-your-preferred-model) to start with just `hach` next time. If you’re upgrading from 0.1.26 or earlier, [move your permission settings before installing](docs/running-hach.md#migrate-settings-from-0126-or-earlier).
