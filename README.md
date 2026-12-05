# Hach

Hach is a terminal coding agent written in Haskell. Give it a task in your project directory: it can read files, edit code, and run commands. Its transcript shows which tools it used and what they returned.

![Hach reading and editing greeting.txt, with the resulting “Hello, explorer!” diff in the transcript](docs/demos/coding-session.png)

## Install

On macOS, install Hach with Homebrew:

```sh
brew install jonbaldie/tap/hach
```

For other setups, [build from source](docs/user-guide.md#build-from-source) or [run Hach in Docker](docs/user-guide.md#docker). If you’re upgrading an older installation, check the [settings migration note](#configuration) first.

## Start a session

From the project directory you want Hach to work in, sign in to OpenRouter (the default provider). Enter your API key at the hidden prompt. Replace `MODEL_ID` with a tool-capable model ID from [OpenRouter’s model catalog](https://openrouter.ai/models):

```sh
hach auth login openrouter
hach --model MODEL_ID
```

At the prompt, try **“Find the test suite and explain how to run one test.”** Press Enter and follow the file reads in the transcript. Ask a follow-up in the same session, or press Ctrl+Q to quit. Run `hach --continue` from the same directory to pick up where you left off.

Prefer another provider? See [ChatGPT subscription sign-in](docs/user-guide.md#chatgpt-subscription) or [OpenAI-compatible APIs](docs/user-guide.md#openai-compatible-apis), including local servers.

## Configuration

**Upgrading from 0.1.26 or earlier?** [Migrate your settings, permission rules, and hooks before installing](docs/user-guide.md#configuration). Hach does not import them automatically.

See the [user guide](docs/user-guide.md) for headless runs, provider settings, and spending limits. Run `hach --help` for CLI options, browse the [recorded demos](docs/demos/), or read the [architecture decisions](docs/adr/).
