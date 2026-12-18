# Give the main model a single-shot Critic tool

The main model needs a way to challenge its work before it reports a result. It decides when to ask for review and can supply a focus for each call. The Critic can question the evidence and suggest changes. The user's instructions remain authoritative.

## Decision

Expose `critic` in the extended tool profile. Each call starts a fresh inference request with no tools. Hach labels the reply as independent advice and charges the reported usage to the run budget. An empty reply or a request to call a tool counts as a failed review.

By default, the Critic follows the session's current provider, model, and effort. Users can [configure a separate inference connection](../running-hach.md#ask-for-an-independent-review). That provider receives a transcript, which can contain file contents and command output.

## Review limits

The transcript includes user prompts, assistant replies, tool calls and outcomes, and goal messages. Hach keeps the original history across manual and automatic compaction within a session. A resumed session starts from the saved conversation.

Hach limits each rendered message to 6,000 UTF-16 code units and each tool argument payload to 400. It fits the newest messages into the remaining context first. The Critic can only assess the evidence it receives.

## Alternatives

A goal evaluator or stop hook would tie review to a stopping decision. The main model also needs feedback while work is in progress.

A workspace subagent would need permission to run tools and its own turn limit. A single inference request keeps the review read-only. Antigravity and Grok Build manage their own tool loops, so Hach cannot enforce this contract with them.
