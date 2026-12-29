# godel: Pi as a second harness

Status (2026-12-29): built in godel (steps 3 to 7). Step 1 is in review
(`notdiamond-code-proxy` PR #514), and godel's notes are to be updated once it
is released. Step 2 (ENG-6218) is merged: PR #3 in the
integrations repository. How to use it: "Pi" in `MANUAL.md`.

A **harness** is the program that runs the agent: it sends requests to a
model and carries out the tool calls the model makes. godel has one harness
today, Claude Code. This plan adds [Pi](https://github.com/earendil-works/pi)
as a second one, for writing changes and for reviewing them.

Everything here was tested with Pi 1.12.0, against a fake model server and
with real models; see [What was tested](#what-was-tested).

## Decisions

| Topic | Decision (2026-12-29) |
|---|---|
| Default harness | Claude. Existing tasks have no `:harness` and count as Claude |
| What Pi can do | Author tasks and chats, run independent reviews (`v r`, `v R`) and run walkthroughs (`v w`, `v W`) |
| Mixing | The reviewer's harness is independent of the author's: Pi can review Claude's work and the reverse |
| Models | Pi's `anthropic`, `openai` and `google` providers |
| Routing | Claude models and Not Diamond go through the Not Diamond proxy. OpenAI and Gemini models go directly to their providers |
| Credentials | One API key per provider, exported in the user's shell profile. godel gives them to Pi only. Claude Code keeps its own login |
| Tool permissions | Pi runs every tool without asking. Accepted for now |
| Compaction bug (ENG-6067) | Fixed in the proxy, as a separate PR that Erik reviews |
| Not Diamond's code | Installed by the user into `~/.pi/agent`. godel never copies it, because that repository is private and this one is public |

## Design

```
 godel (Emacs)                                Pi, in a ghostel terminal
 ┌──────────────────────────┐                ┌───────────────────────────────┐
 │ start, resume            │─ pi --session-id ID ─▶                         │
 │ send a prompt            │─ local socket ▶│ godel extension (new)         │
 │ board state              │◀ bin/godel-hook│   status, prompts, MCP server │
 │ review comments, showing │◀ MCP (HTTP) ───│   (walkthroughs only)         │
 │ code in the editor       │                │                               │
 └──────────────────────────┘                │ Not Diamond marker extension  │
                                             │   (official, user-installed)  │
                                             └───────┬───────────────┬───────┘
                                       Claude models │               │ OpenAI, Gemini
                                       + Not Diamond ▼               ▼
                                         Not Diamond proxy     provider's API
                                                 ▼
                                             Anthropic
```

An **extension** is a TypeScript file that Pi loads at start-up and that can
react to Pi's events. godel loads its own with `-e`, for the sessions it
starts and no others.

### Author sessions

| Concern | Claude today | Pi |
|---|---|---|
| Terminal | `claude-code-ide` on ghostel | ghostel directly (`ghostel-exec`), because `claude-code-ide` always adds Claude-only flags |
| Buffer name | `*claude-code[REPO/SLUG]*` | `*pi[REPO/SLUG]*`; the terminal must not be allowed to rename it (`ghostel-set-title-function` nil) |
| Start and resume | `--session-id`, then `--resume` | `--session-id` for both: it creates the session, or opens it if it exists |
| Is there a conversation to resume? | the transcript file exists | the same test: Pi doesn't write the file until the first prompt |
| Model | `--model VALUE` | `--model PROVIDER/ID` |
| Effort | `--effort` | `--thinking`, with the same level names. For Not Diamond, `max` must reach the proxy as an effort by name to select the quality λ. By default Pi sends that model a token budget instead, so its `models.json` entry needs `thinkingLevelMap` for `xhigh` and `max`, and `forceAdaptiveThinking` (see `MANUAL.md`). The integration's own file doesn't have them yet |
| Checking the model | `SessionStart`, or `/proc` on a resume | the extension always reports the model and the address its requests go to |
| Sending a prompt | paste into the terminal, then Return | through the extension's socket |
| Trust question | read from the screen | godel asks in the minibuffer, then passes `--approve` or `--no-approve`. Only needed when the repo has Pi's own project files (`.pi/` settings or extensions, or `.agents/skills`) |
| Permission mode | `--permission-mode` | only "plan", which becomes read-only tools. The menu says that Pi doesn't ask |

**Sending prompts.** The extension listens on a Unix socket (a file through
which programs on one machine exchange data) whose path godel passes in the
environment. Whatever arrives becomes a user message
(`pi.sendUserMessage` with `deliverAs: "followUp"`). A message that arrives
while Pi is working waits for the current turn to finish, and a half-typed
draft in Pi's input box is left alone. godel therefore never reads Pi's
screen. The path must stay under about 100 characters, so the sockets go in
`$XDG_RUNTIME_DIR/godel/`. The file appears when Pi is ready for prompts, which
is how godel knows.

**Checking the address.** If a session on a Claude model is not using the
proxy's address, routing and logging are silently lost. godel treats that as
a model mismatch and stops the session before sending the prompt.

### Status

The extension runs `bin/godel-hook` with the same event names that Claude's
hooks use, so `godel-status.el` needs few changes.

| Pi event | Sent as | Notes |
|---|---|---|
| `session_start` | `SessionStart` | session ID, file, model, address. After `/new` or `/fork` the task follows the new session |
| `before_agent_start` | `UserPromptSubmit` | |
| `tool_execution_start` | `PreToolUse` | Pi calls the file argument `path`; `godel-status-tool-summary` must accept it |
| `ui_prompt_start` | `Notification` | only when another extension asks something while Pi is working; `ui_prompt_end` then sends `PromptAnswered` |
| `agent_settled` | `Stop` | not `agent_end`, after which Pi may still retry or compact |
| `agent_settled` after an error | `Notification` | a rejected key or an unreachable proxy shows as "needs attention" with the message |
| `model_select` | `PreModelSwitch` | |
| `session_shutdown`, reason `quit` | `SessionEnd` | Pi must wait for the hook to finish before it exits |

### Models

- `godel-pi.el` gets the list from Pi (`--mode rpc`,
  `get_available_models`) and caches it, refreshed when `pi --version` or the
  extension setup changes.
- `godel-pi-providers` (default `anthropic`, `openai`, `google`) limits the
  list. This matters: Pi also offers every Bedrock and OpenRouter model
  whenever it finds those keys in the environment, more than 600 of them.
- The three providers still have 83 models, including dated duplicates and
  special-purpose ones. `godel-pi-hidden-models`, a list of regexps, hides
  those by default, which leaves 58.
- The list shows each model's ID as well as its name, because for OpenAI and
  Gemini the ID is what one types.
- Each entry is a plist like Claude's, plus `:harness pi`. Values are
  `PROVIDER/ID` (`anthropic/notdiamond`, `openai/…`, `google/…`), so they
  can't be confused with Claude's.
- `R` on the board offers only the models of the task's own harness, because
  a conversation can't move between harnesses. Within Pi it can move between
  providers.

### What goes through the proxy

| | Not Diamond, Claude models | OpenAI, Gemini |
|---|---|---|
| Proxy check before launch | yes | skipped, so they work while the proxy is down |
| Not Diamond picks the model | only for `anthropic/notdiamond` | no |
| `SPC G l` log panel | works, because Pi sends its session ID | nothing to show; godel says why |

**The marker.** Not Diamond's extension adds a short marker to each message
typed by a person, which tells the proxy when to make a routing decision. In
testing it added the marker, and a session ID header, to requests to OpenAI
and Google too. They are harmless but serve no purpose there. Limiting both
to models whose address is the proxy's is a change of about three lines,
which was tested and works. It belongs in the integration itself, as a
second small PR.

### Independent reviews on Pi

A review stays a headless run that gets the task's prompt, the author's
briefing and the diff, and answers with a `<findings>` block. For Pi:

```
pi --no-session --mode json --model M --tools read,grep,find,ls --no-approve   (prompt on stdin)
```

- `tool_execution_start` events give the board's progress text.
- The last assistant `message_end` holds the answer. `godel-pi-result` turns it
  into the JSON line that Claude's headless runs end with, so every parser
  (findings, briefing, ship draft) reads both.
- **Errors must be read from that message's `stopReason`.** In JSON mode Pi
  exits with status 0 even when the provider rejected the key.
- Standard input must be closed. Otherwise Pi waits for it forever.

### Walkthroughs on Pi

A walkthrough is an interactive session in the task's worktree, in the buffer
`*pi[REPO/SLUG:review]*`, shown in the right side window like Claude's.

- It uses the same three godel tools (`godel_show_location`,
  `godel_add_comment`, `godel_list_comments`) from the MCP server that
  `claude-code-ide` already runs in Emacs. MCP is the protocol through which
  an agent calls tools provided by another program.
- godel registers the session with that server
  (`claude-code-ide-mcp-server-session-started`) and passes its URL to the
  extension, which adds the server with `pi.registerMcpServer`. The three
  tools are declared to the model directly and the server's others are hidden.
- `--tools 'read,grep,find,ls,mcp__emacs_tools__godel_*'` makes the session
  read-only apart from those tools.
- The registration must be removed when the buffer is killed.
- `godel-reviewer--calling-task` recognises a walkthrough by its buffer name,
  so it must accept Pi's name as well.
- The first message goes through the socket. The session gets no
  `GODEL_SERVER`, so it never reports as the task.

### Choosing the reviewer

- `v r` and `v w` use `godel-reviewer-model`, as now. The default remains Not
  Diamond on Claude; setting it to a Pi value such as `anthropic/notdiamond`
  makes Pi the default reviewer. The menu shows the actual default.
- `v R` and `v W` list the models of both harnesses, with Pi's marked "Pi".

### Asking the author

Ship drafts and reviewer briefings ask a **fork** of the author's session: a
copy that has the conversation but can't affect the original. Which command
is used depends on the author's harness, not the reviewer's. For Pi:

```
pi --fork SESSION-FILE --session-dir TEMP --mode json --tools read,grep,find,ls --no-approve
```

`--fork` can't be combined with `--no-session`, so the copy goes into a
temporary directory that godel deletes afterwards. For fixed Claude models the
request still *declares* every tool the session had, and tells the model of the
change in a later message; if the model calls one of the others anyway, Pi
refuses it ("Tool bash not found"). `run-pi-tests.sh` checks exactly that.

## Setup

Done once by the user; the steps are in `MANUAL.md`: install Pi, export the
API keys, install Not Diamond's Pi integration. Before the first launch
`godel-pi-prepare` checks each of them and names what is missing.

**The keys come from a login shell,** not from Emacs's environment. On this
machine Emacs had older keys, from the environment Doom saves (`doom env`), and
no Gemini key; and setting current ones in Emacs would give them to everything
it starts, Claude included. So godel runs `$SHELL -l -c 'env -0'` once, keeps
the three variables in memory, and puts them only into the environment of Pi's
processes. `ANTHROPIC_API_KEY` is still removed from every Claude launch. A key
stored in Pi (`pi auth login PROVIDER --api-key`) takes priority. `SPC G M`
reads them again.

This doesn't make an exported key private to Pi: a Claude Code started from a
terminal still sees it. Only storing the key in Pi does.

## Steps

| # | Step | Done when |
|---|---|---|
| 1 | **Proxy PR for ENG-6067**, in the proxy's repository, reviewed by Erik | merged, and released in a version installed here |
| 2 | **Marker PR** in the integrations repository: mark only requests that go to the proxy. | merged and installed |
| 3 | **Separate the harness code.** Add `:harness` to tasks and model entries; `godel-agent-*` functions choose by harness; one function each for "run a headless review" and "ask the author". No change in behaviour | all 159 existing tests pass unchanged |
| 4 | **Pi authors.** The extension, `godel-pi.el`, the harness option in the new-task menu, the board label, the window layout in `config.el` | a Pi task and a Pi chat run, resume after an Emacs restart, and take feedback |
| 5 | **Ask a Pi author.** Ship drafts and briefings from a fork | `P p` drafts from the Pi conversation, and Claude can review a Pi task with a briefing |
| 6 | **Pi reviewers.** Structured reviews, then walkthroughs | a Pi review's findings can be accepted, and a Pi walkthrough shows code and adds comments, for a Claude task and a Pi task |
| 7 | **Keys and docs.** `SPC c t`, `SPC c p` and `SPC c e` act on the Pi session in a Pi task; update `MANUAL.md` and `PLAN.md` | the manual covers setup, choosing a harness and the differences |

Steps 1 and 2 are independent of the rest and of each other. Steps 5 and 6
both need step 4.

### Step 1 in more detail

When a conversation gets too long, a harness **compacts** it: it replaces the
older part with a summary. The proxy should then make a new routing decision,
because the conversation is suddenly much shorter. It recognises compaction by
Claude Code's wording, and Pi's wording is different.

| Request | Before the fix | After |
|---|---|---|
| A typed prompt | new decision | new decision |
| Pi's request for the summary | keeps the current model, as for Claude Code | unchanged |
| First request after compaction, in the middle of a tool loop | **keeps the old model** | new decision |

- The change is to accept the opening sentence of Pi's summary message as
  well. It is about 7 lines, plus tests that use Pi's real messages.
- The PR should answer the ticket's open question: the summary request does
  not carry the marker, and Pi may send two such requests for one compaction.
- godel doesn't depend on the fix. Pi's Not Diamond model has a window of 1M
  tokens, so Pi compacts by itself only at about 984,000 tokens.

### Files

| File | Change |
|---|---|
| `godel-pi.el` | new: launch, buffers, socket, model list, setup check, headless commands |
| `pi/godel.ts` | new: the extension |
| `godel-agent.el` | choose by harness; Claude's code moves into its own functions |
| `godel-models.el` | `:harness` on entries; the launch environment for Pi |
| `godel-status.el` | `path` in tool summaries; the address check |
| `godel-new.el`, `godel-board.el` | the harness option; labels; `R` within one harness |
| `godel-reviewer.el`, `godel-review.el`, `godel-ship.el` | run through the harness functions; pickers; menu labels |
| `godel-logs.el` | explain why there are no entries for OpenAI and Gemini |
| `config.el` | the layout functions recognise `*pi[…]*` buffers; `SPC c` keys |
| `test/` | ERT tests for all of the above, and a script that runs real Pi against a fake model server |

## What was tested

**`test/run-tests.sh`** (180 tests; the 159 from before are unchanged) needs no
Pi. **`test/run-pi-tests.sh`** runs godel against a real Pi and a fake model
server: a task from prompt to ship draft with a restart on another model, a
review and a walkthrough by Pi, what is said when something is wrong, the
model list, and that the author's copy can't write. Run it after updating Pi.

**In Doom, with real models** (2026-12-29, terminal mode, isolated from the
user's Emacs):

| What | Result |
|---|---|
| A task through the menu (`h`, `-m`, `RET`) on Haiku 5.5 | fixed a bug, ran a check, "needs review" with a notification |
| The session on screen, scrollback, `SPC c t` / `p` / `e` / `w`, `SPC G g`, `SPC G l`, typing into Pi | work |
| Reviews of it by GPT-5.4 mini, Gemini 3.5 Flash, Not Diamond, and Haiku in Claude | each briefed by the Pi author, each with findings |
| Walkthrough on GPT-5.4 mini | showed the file, added a comment when asked |
| Feedback, ship draft | applied and *addressed*; drafted |
| Emacs restart, then `RET` | same conversation, still "needs review" |
| Chats on GPT and Gemini | work, without the proxy |
| A Claude task, feedback to it, and a review of it by Gemini | work as before |
| Effort of a fixed Claude model through the proxy | applied: 2,666 output tokens at high, 736 at low, for one prompt. The proxy's log shows "low" for both |

Not tested: GUI Emacs, a question from another Pi extension
(`ui_prompt_start`), `gh pr create` for a Pi task (the same code as for
Claude), and a compaction in a live session.

## Risks

- **No permission prompts.** Pi can run any command with the user's rights. A
  worktree separates files, not access. If this becomes a problem, the
  extension can ask before chosen tool calls (Pi's `tool_call` event can block
  a call). Reviewers are not affected: they get no shell or editing tools.
- **Cost.** Everything Pi does is billed per token to the user's API keys,
  including reviews and briefings.
- **Pi changes quickly.** There were six releases in December 2026 alone.
  The extension relies on documented events, and the script in `test/` can be
  rerun after an update.
- **MCP server internals.** Registering a Pi session uses functions of
  `claude-code-ide` that it doesn't document for other packages.

## Out of scope for now

- Emacs's other tools (xref, imenu, diagnostics) in Pi author sessions. The
  MCP connection used for walkthroughs would make this a small addition.
- Sending a selection to Pi (`SPC c a`), which uses Claude Code's editor
  protocol.
- Other Pi providers, and Pi's own subagents.
- Moving a conversation from one harness to the other.
