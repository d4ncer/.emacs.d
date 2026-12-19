# pstack in agent-shell

[pstack](https://github.com/cursor/plugins/tree/main/pstack) is Lauren Tan's
Cursor skill stack. This configuration does not port it. The skills stay in
each agent, and `lisp/+agent-shell-pstack.el` adapts how agent-shell drives
them. agent-shell is an ACP client above the harness, so it can add things a
single-harness port cannot. The skills' own text stays untouched. Where a
skill fans out, Emacs runs the fan-out instead, and each shape's contract and
triage line restate that skill's rules for its members and lead. The shapes
differ from upstream in places; see
[Differences from upstream](#differences-from-upstream).

## Layers

| Layer | Status | Scope |
|---|---|---|
| 0. Skills in agents | Done | pstack installed in Claude Code and Codex |
| 1. Sticky mode and guard | Done | `+agent-shell-pstack-mode`, `+agent-shell-pstack-guard-mode` |
| 2. Cross-vendor panels | Done | `how`, `why`, `swarm` and `reflect` members run as read-only sibling shells; `interrogate` reviewers run in sandboxed worktrees here; `arena` candidates run in sandboxed worktrees, here or on a remote host |
| 3. Views | Partial | Live panels and agent plans views; decision trail is planned |

## Layer 0: install the skills

- Claude Code uses the first-party plugin. Run `/plugin marketplace add
  cursor/plugins` and `/plugin install pstack@cursor-plugins` in a terminal
  `claude` session, then `/pstack:setup-pstack`. Model roles are written to
  `~/.claude/rules/pstack-models.md`.
- Codex uses the harness-neutral mirror. Run `npx skills add backnotprop/pstack`,
  select every skill and Codex, then `$setup-pstack`. Model roles are written
  to `~/.agents/pstack-models.md`.

Both ACP adapters load these installs: `claude-agent-acp` reads user settings
and plugins, and `codex-acp` runs `codex app-server`. Their commands appear in
agent-shell slash completion as `/pstack:<skill>` and `$<skill>`.

## Layer 1: sticky mode and guard

`C-c p` in an agent shell toggles `+agent-shell-pstack-mode`. The next prompt
is sent as `/pstack:poteto-mode <prompt>` or `$poteto-mode <prompt>`, chosen by
the agent config identifier in `+agent-shell-pstack-invocations`. Later prompts
in the same session carry `+agent-shell-pstack-reminder` as a trailing text
block. A prompt that already starts with a command is sent unchanged. A new
session id loads poteto-mode again; toggling the mode does the same after a
context compaction.

The mode installs an outgoing-request decorator on the shell's ACP client,
chained after any existing decorator. Only the ACP request changes. The buffer
and transcript keep the typed text.

`+agent-shell-pstack-guard-mode` is global and enabled with agent-shell. It
wraps `agent-shell-permission-responder-function`: execute tool calls matching
`+agent-shell-pstack-irreversible-patterns` (force pushes, history rewrites,
merges, infrastructure changes, SQL drops) always reach the interactive prompt;
everything else goes to the wrapped responder. The guard only sees requests
the agent sends. Session modes in `+agent-shell-pstack-unguarded-modes` skip
permission prompts, and agent-side "always allow" rules never reach Emacs, so
keep agent-side `ask` rules for these commands as well.

## Layer 2: cross-vendor panels

Upstream panels mix model families. Ports to one harness lose that, or shell
out to other vendors' CLIs. Here Emacs starts each panel member as an agent
shell for a configured agent. `lisp/+agent-shell-pstack-panel.el` holds the
panels, and `+agent-shell-pstack-panel-mode` is global and enabled with
agent-shell. It covers the `how`, `interrogate`, `why`, `swarm`, `reflect`,
`arena` and `delegate` shapes in `+agent-shell-pstack-panel-shapes`. `how`,
`why`, `swarm` and `reflect` members only read. An `interrogate` reviewer
proves its findings by running code, so each runs in a sandboxed worktree;
see [Interrogate panels](#interrogate-panels). A `why` member searches
one evidence source, such as git history, tickets, chat or docs, through its
tools and MCP servers, and cites each item it finds. A `swarm` worker checks
one slice of the brief and leads its report with PASS, ISSUES or BLOCKED.
A `reflect` reviewer, up to three of them, reads the lead's own agent-shell
transcript, whose path Emacs puts in its brief, through one lens and
proposes lessons routed to the skill or rule each should change; the lead
sorts them and waits for your approval before editing a skill. A lead that
keeps no transcript has the request rejected. The transcript holds the
whole conversation, tool output included, so a reviewer on another vendor
sees all of it. `arena` candidates write code, so each runs in its own
sandboxed worktree; see [Run an arena](#run-an-arena) and the design in
`docs/AGENT-SHELL-PSTACK-ARENA.md`. A `delegate` hands the whole task to
one agent, which commits on a branch of its own; see
[Delegate panels](#delegate-panels).

Complete `pstack-panel` request blocks appear as compact cards with the shape,
members, brief, timeouts, and arena rubric and judge. After a panel starts,
its card shows the panel id and live phase; `C-c P` opens the panels view.
Press `RET` or click to toggle the original JSON source, and press `TAB` to
expand or fold a long brief. Copying the region preserves the original text.
Run `M-x +agent-shell-pstack-card-refresh` to render an existing conversation.
`+agent-shell-pstack-card-mode` controls this rendering globally.

### Request a panel

A lead is a shell with `+agent-shell-pstack-mode` on. Its priming prompt
carries the protocol, which names every agent in `agent-shell-agent-configs`
that has a read-only mode and tells the lead to request a panel whenever a
skill calls for one, in place of any subagents the skill would start. Upstream
`why` and `reflect` start no subagents and `how` starts one, so those shapes
are fan-outs Emacs adds. Every later prompt
adds one line that restates the rule and names
`var/pstack-panels/PROTOCOL.md`, which Emacs rewrites with the current
protocol, so a lead that compacted its context can reread it. The lead ends
its final message with a fenced block, then ends its turn:

````
```pstack-panel
{"version":1,"shape":"how","brief":"...","timeout":900,
 "members":[{"role":"data-flow","agent":"codex","focus":"..."}]}
```
````

- `version` is 1.
- `shape` names an entry in `+agent-shell-pstack-panel-shapes`.
- `members` lists 1 to 4 members, or as many as a shape's `:max-members`
  allows: 8 for `why` and `swarm`, 3 for `reflect`. Each `role` matches `[a-z0-9-]+` and is
  unique. Each `agent` is one the protocol named. `focus` is optional.
- A member may add `model`, `effort` and `subagent`, values its agent
  offers such as `"opus"`, `"high"` and `"comment-sicko"`; see
  [Models and effort](#models-and-effort).
- `timeout` is 1 to 3600 seconds. It defaults to
  `+agent-shell-pstack-panel-default-timeout`, 900. When it runs out, a
  phase whose unsettled members still run a command, such as a test
  suite, is extended a minute at a time, up to `+agent-shell-pstack-panel-max-runtime`, 7200 seconds,
  from the phase's start. The timeout reason then says how long it ran.
  On a remote host the runner does the same with the run's deadline, and
  the laptop keeps the workspace awake for each new one. An arena or delegate
  never runs past its limit, which its members' logins must outlast;
  docs/PSTACK-TIMEOUTS.md lists every clock and what owns it.

Emacs reads the first complete block in the lead's message, as it reaches a
live `turn-complete` or the tool call that ends the message, so a restored
session never starts a panel. A turn the agent starts without a prompt, such
as Claude Code's after a background task ends or another session messages it,
counts too: Emacs ends it at the adapter's usage update for its result, after
`+agent-shell-drive-unprompted-quiet` seconds of quiet with no tool call
running, or at the next prompt. A lead that calls a tool after its block has
broken the protocol: Emacs starts the panel anyway and interrupts the lead's
turn, so the lead waits for the reports instead of working around them. The
follow-up opens by naming the interrupted call, which may not have finished. The
panel id is the first 12 hex digits of the SHA-1 of the session id and the
block, and Emacs ignores a block it has seen. A malformed block gets a prompt
back that says why it was rejected.

Emacs reads only the fields above. Any other key, in the request or a
member, is ignored without a word, except that a delegate request refuses
`rubric`, `judge` and `judge_timeout`.

The request travels over ACP rather than through a file inbox. The lead needs
no write permission, which plan modes often refuse, and its shell identifies
it.

### Keep members read-only

Each member starts through `+agent-shell-drive-start :policy 'read-only` in the
lead's directory. Three layers keep it read-only:

1. The session mode comes from `+agent-shell-drive-read-only-modes`: `plan`
   for Claude Code and `read-only` for Codex.
2. A buffer-local permission responder approves `read`, `search`, `fetch` and
   `think` tool calls once and rejects everything else. It leaves the dialog
   to you only when a request offers no way to reject.
3. Once the session is initialized, Emacs kills a member whose mode differs
   from the requested one, before it sees the brief. Upstream treats a
   refused mode as optional and carries on, so this check is what catches it.

The guard wraps the default responder, so it leaves members' responders
alone. Members are never displayed.

Members keep the MCP servers their agent loads, by choice: they give useful
context even for reading. These layers do not fully contain MCP writes. A
2026-10-31 probe found that a tool which declares itself read-only runs in
both agents without Emacs being asked, and that Claude Code in plan mode
never asks Emacs about MCP calls, relying on the model to decline writes.
Denying write tools by name in each agent's own permission settings, for
members only, would close that gap; it is deferred.

A member's prompt opens with the operator's rules from pstack's
`poteto-mode/worker.md`, as upstream asks of every agent's kickoff, then
gives the brief, its focus and the shape's contract. Emacs takes the first
of `+agent-shell-pstack-panel-worker-globs` that matches an installed
`worker.md`, `~/.claude/skills` before the plugin cache, or
takes `+agent-shell-pstack-panel-worker-file`, and inlines its text after
the line `Read FILE before anything else.`, because a sandboxed or remote
member cannot read the file. With no `worker.md` installed the prompt opens
with the brief. Its report
is the final text of its turn, after its last tool call. When Claude Code asks
to leave plan mode with a plan longer than that text, the rejected plan is the
report. A turn that ends `cancelled`, `refusal`, `max_tokens` or
`max_turn_requests` settles the member as `error` with that reason, and so
does an `error` event while the member's brief runs.

### Models and effort

pstack's `/setup-pstack` writes a model and effort per role, such as
`arena runners: fable medium, opus medium, inherit-parent`. The lead reads
that rule and picks each seat's agent, `model` and `effort` in its request:

````
```pstack-panel
{"version":1,"shape":"interrogate","brief":"...","timeout":1200,
 "members":[{"role":"fable","agent":"claude-code","model":"fable","effort":"medium"},
            {"role":"opus","agent":"claude-code","model":"opus","effort":"medium"},
            {"role":"parent","agent":"claude-code","model":"inherit","effort":"inherit"}]}
```
````

Emacs applies them as ACP session config options when the member's session
starts: `model` as the option of category `model` and `effort` as the one
of category `thought_level`, after the agent config's own
`:default-config-options`. The values are the agent's own, as its model
picker shows them; `"inherit"` takes the lead's current value and needs the
member to run the lead's agent. Without them a member runs on its agent's
defaults. An agent may decline a value it does not offer, so once the
session is up Emacs reads back what it runs on, and the follow-up gives each
member a `Ran on:` line, naming what the agent offers when a requested value
was not applied. The request card shows the requested values. A remote
arena or delegate carries them in its job.

`subagent` runs the member as a named agent definition, such as
`comment-sicko` from `~/.claude/agents`. Emacs sets it as the option whose id
is `agent`, which Claude Code advertises with every definition it found;
Codex has none, so the follow-up says it was not applied. The member keeps
its read-only mode or sandbox, so a definition that edits code only
reports what it would change. A `subagent` the member ran as shows on its
`Ran on:` line.

### Reports and the follow-up

Emacs writes each report once to
`var/pstack-panels/<panel-id>/<role>.md` under
`+agent-shell-pstack-panel-directory`. When the write fails, say on a full
disk, the member still settles, its text goes inline without a report path,
and its section says why. A member still working at the timeout
settles with its partial text. A member whose shell ends early settles with
the reason. When every member has settled, Emacs prompts the lead with each
member's agent, state, report path and report text, then the shape's triage
line. The lead still triages and judges. A delegate's or arena candidate's
report also gets `<role>.result.json`, naming its result commit; see
[Walkthroughs and code links](#walkthroughs-and-code-links). A sandboxed
member that settles as an error or a timeout keeps its agent's session
logs, the `.jsonl` files in its sandbox's config folder, in
`<role>.sessions/` before that folder is deleted.

Delivery uses `+agent-shell-drive-send`, which never interrupts a busy lead or
an unsent draft. Emacs retries on the lead's next `turn-complete` or
`prompt-ready`, and each follow-up is sent once.

Panels live in memory. Restarting Emacs ends the lead and every member, so an
interrupted panel does not resume. An arena on a remote host is the
exception; see [On a remote host](#on-a-remote-host). A delegate that worked
in the lead's checkout leaves a record that lets Emacs return the checkout
later; see [Delegate panels](#delegate-panels). Killing the lead
stops its unfinished panels. The panel and member structs only gain slots at the end and carry
a schema number, `+agent-shell-pstack-panel--schema`. Loading the library
again outside the reload command drops finished panels from another schema,
with a message, rather than letting a changed struct break them. It keeps
unfinished ones and names them; run the reload command to carry them over.

### Turn failures

ACP has no stop reason for a turn the provider failed, so an adapter may end
it with `end_turn` and the provider's error as its text. Every member, in
every shape and on a host too, classifies each finished or failed turn with
`+agent-shell-drive-failure`, from the first of:

- a cancelled turn after Emacs rejected a permission, classified as `refused`
  with the refused action titles;
- a JSON-RPC error on the prompt whose data names an `errorKind` (Claude
  Code) or a `codexErrorInfo` (Codex);
- a turn that saw Codex's `_meta.codex.error` warning and ends with exactly
  that error's message;
- a whole final message matching the agent's `:failure-patterns` in
  `+agent-shell-sandbox-agents`, such as Codex's capacity line. A report that
  merely mentions such a line does not match.

The drive library advises agent-shell's error and notification handlers, for
the shells it watches only, so the error data and Codex's warnings reach it.
Kinds are `rate_limited`, `quota_exhausted`, `overloaded`, `transport_lost`,
`auth_required`, `context_exhausted`, `budget_exhausted`, `policy_denied`,
`internal_error` and `provider_error`.

A `rate_limited`, `overloaded`, `transport_lost` or `internal_error` failure
is retried once: after `+agent-shell-pstack-panel-retry-delay` seconds, 60
by default, Emacs asks the same shell to continue where it left off. No retry
starts past the phase's timeout or an arena's deadline. Any other kind, a
second provider failure, or a retry that does not fit settles the member as `error`.
It keeps its text, report, commits and transcript, and the follow-up says
what failed, such as `Codex was overloaded: Selected model is at capacity.`
A `refused` turn gets one immediate continuation in the same shell. Emacs
names the refused actions and asks the member to finish without file edits,
escalated commands, or networked commands. This recovery does not consume
the provider retry. A second refused turn settles as `error`, saying Emacs
already asked once. Cancellation without a refusal remains an error.

A host's status and report carry each member's `failure_kind`.

### Reloading live

After editing pstack code, run `M-x +agent-shell-pstack-reload`. It reloads
the already loaded libraries in dependency order and adopts changed option
defaults when the current value still equals the old default. Other option
values and enabled global minor modes are preserved. Each `defvar-keymap`
in those libraries is rebuilt in place, and the `use-package` forms in
`modules/mod-ai.el` that configure them are evaluated again, so their
bindings and settings apply too. Panels and remote
records carry over to changed struct layouts slot by slot by name: new slots
take their defaults, and records whose layout is unchanged keep their
identity. If an unfinished panel holds a value in a slot the new code
removes or renames, the command loads nothing and names the panels; retry
after they finish. The summary names the libraries reloaded and options
reset, and counts the panels carried over.

### Interrogate panels

Upstream interrogate keeps only the findings a run proves, so its
reviewers need somewhere to run. An interrogate panel prepares like an
arena: Emacs snapshots the lead's working tree, uncommitted changes
included, gives each reviewer a detached worktree of it, checks logins
and runs the profile's `:preflight`, then starts each reviewer in a
sandbox rooted at its worktree, with the same reads refused as an
arena candidate's. A reviewer may write tests and repro scripts there,
and its contract asks for each finding's exact command, its output and
the output the intent requires, leaving out anything it did not run.

When every reviewer has stopped, Emacs captures each worktree as an arena
does, then finishes: there is no rubric and no judge. The follow-up gives
each reviewer's worktree, what it changed there against the base, and its
findings, then tells the lead to rerun each command in that worktree, keep
only the findings whose output shows a failure that breaks the intent, and
report them without applying fixes. The worktrees stay until you clean the
panel up with `x` in the panels view or `M-x
+agent-shell-pstack-arena-clean`.

An interrogate panel needs what an arena needs: a sandbox backend, an
agent in `+agent-shell-sandbox-agents` and a lead in a git repository. It
always runs here, even when the repository's profile names a `:host`.

### Run an arena

An arena runs arena's Fan out and Cross-judge phases; the lead keeps Frame,
Pick, Graft and Verify. It needs a sandbox backend, macOS's or Linux's, and
a lead inside a git repository with a commit and no submodules. A sparse checkout carries over. Each
candidate's worktree gets the lead's patterns, and the follow-up names any
file a candidate changed outside them. Git LFS files are captured as
pointers, and the follow-up flags a candidate that changed one. The
protocol describes arenas only when some configured agent has an entry in
`+agent-shell-sandbox-agents`. Every member signs in with the access token
of the host's own login, never a refresh token. Before any member starts,
Emacs checks that each agent's login outlasts the arena, refreshes it once
on the host if not, and refuses the whole arena if one still falls short;
see Host logins in [the arena design](AGENT-SHELL-PSTACK-ARENA.md).

The request adds three fields to the panel block:

````
```pstack-panel
{"version":1,"shape":"arena","brief":"The task, identical for every candidate",
 "rubric":["correctness","simplicity","tests"],"timeout":2400,"judge_timeout":900,
 "members":[{"role":"opus","agent":"claude-code"},
            {"role":"codex","agent":"codex","focus":"optional direction"}],
 "judge":{"agent":"codex"}}
```
````

- `members` lists 2 to 4 candidates, each on an agent in
  `+agent-shell-sandbox-agents`, so the judge has results to compare. The
  roles `judge` and `base` are reserved.
- `rubric` lists 3 to 6 criteria. Only the judge sees them.
- `judge` is optional, on an agent in `+agent-shell-sandbox-agents`, and
  may name a `model` and `effort` as a member does. By default it is the
  first such agent whose identifier differs from the lead's, or the first
  such agent when the lead's is the only one. Either way it runs in a
  session of its own, never a candidate's; Emacs does not check vendors.
- `timeout` bounds the candidates, and `judge_timeout` bounds the judge,
  900 seconds by default.

The panel moves through these phases, shown in the panels view and the
lead's mode-line help:

1. `interrupting`, only for a request found mid-turn: Emacs waits for the
   lead's interrupted turn to end, so its last edit lands in the base.
2. `preparing`: `lisp/+agent-shell-arena-git.el` snapshots the lead's
   working tree as a base commit and gives each candidate a detached
   worktree under `+agent-shell-pstack-arena-directory`. A failure here
   rejects the arena and discards what it made.
3. `candidates`: each candidate starts through `+agent-shell-drive-start`
   with a `+agent-shell-sandbox` rooted at its worktree. The sandbox
   refuses writes outside the worktree and refuses reads of the lead's
   checkout, `+agent-shell-pstack-panel-directory`, `~/.claude`, `~/.codex`,
   the other candidates' worktrees, every other sandbox's private temp and
   config folders, and the credential locations in
   `+agent-shell-sandbox-secret-reads`, such as `~/.ssh`, `~/.aws`,
   `~/Library/Keychains` and `+private-config-directory`. agent-shell's
   own file reads for the agent obey the same rules. The repository's
   profile, below, can add shared links, which stay readable, and its
   `:read` can reopen a path inside a credential location. The lead's git directory
   stays readable too, so candidates can run read-only git. Every
   candidate gets `TMPDIR`, `GOTMPDIR` and `-Djava.io.tmpdir` in
   `JAVA_TOOL_OPTIONS` pointing at its private temp folder, along with
   `GOTELEMETRY=off` and `GIT_OPTIONAL_LOCKS=0`, and may write the few
   macOS per-user temp and cache paths that xcodebuild, xcrun and the JVM
   need. The candidates' timer starts here.
4. `capturing`: Emacs stops each candidate with every process it started
   as soon as it settles. Once every candidate has stopped, Emacs commits
   each tree under `refs/pstack-arena/<arena-id>/<role>` and checks a
   result that differs from the base out in a separate worktree under the
   arena's `checkouts/` folder. Capture waits for the last candidate
   because a running candidate can read the git directory, so it would
   see an earlier result.
5. `judging`: a judge in a read-only sandbox over the `checkouts/` folder
   gets the task, the rubric, and each changed candidate's label, outcome, checkout, diff stat
   and rationale. It scores each criterion and recommends a base.
6. `finished`: the lead gets one follow-up with each candidate's state,
   result commit, ref, diff stat, rationale and a command that applies its
   diff, `(cd <top level> && git diff --binary <base> <result> | git apply
   --3way)`, then the judge's report and arena's Pick, Graft and Verify
   instructions.

Each candidate's rationale ends with a `## Walkthrough` section, and Emacs
records each candidate with a result commit beside its report, so the
report's `path:line` citations open in that commit; see
[Walkthroughs and code links](#walkthroughs-and-code-links).

With no candidate that changed the base, the arena finishes without a
judge. Killing the lead captures what the candidates made and finishes
without a judge.

Results stay on disk, because grafting can take days. To clean up an
arena, press `x` on its lines in the panels view once it has finished, or
run `M-x +agent-shell-pstack-arena-clean` to choose from every arena on
disk. Either asks first, then removes the worktrees, checkouts, result
refs and the arena's folder through `+agent-shell-arena-git-clean`, which
trusts only the arena's manifest. Read-only trees, such as Go's module
cache in a private clone, are made writable before they are deleted. A
step that fails is reported, and the rest of the cleanup still runs.
Cleaning also removes the panel's
`refs/pstack/review/<panel-id>/` refs first.

#### Repository profiles

Arenas need no setup in an ordinary repository. A repository whose tools
need more registers a profile in `+agent-shell-pstack-arena-profiles`,
from private config rather than this one. Each entry maps a matcher, a
directory compared by true name with the top level or a predicate called
with the top level, to a plist. The first match applies. These are the
keys:

- `:shared` lists paths symlinked from the lead, readable but not
  writable.
- `:private` lists paths cloned into each candidate, with symlinks into
  the lead rewritten to the clone.
- `:copy` lists ignored or untracked paths cloned from the lead, such as
  generated config.
- `:files` maps a path to a function of the candidate's
  `+agent-shell-sandbox` returning the text written there before the agent
  starts.
- `:write` and `:read` add sandbox allowances. Each element is an
  absolute path, a `(regexp . RE)` pattern, or a function of the sandbox
  returning paths or patterns. A pattern suits a tool that makes randomly
  named files in a shared folder, such as `diff`'s
  `/private/tmp/diff.XXXXXXXX`: `(regexp . "^/private/tmp/diff\\.")`.
  `RE` is a `sandbox-exec` regex matched against true names, so it says
  `/private/tmp`, not `/tmp`. It must start with `^` and the literal name
  of a folder below the root, with no `|` outside parentheses, and
  `sandbox-exec` must compile it. Emacs rejects anything else, such as
  `".*"` or `"^/.*"`, which could match the whole filesystem.
  `+agent-shell-sandbox-regexp-quote` quotes a path a function computes.
- `:connect` lists unix socket paths a candidate may connect to, or
  functions of the sandbox returning them. Every other unix socket is
  refused but mDNSResponder's, so a tool that talks to a local daemon over
  a unix socket, such as `/private/tmp/<tool>.sock`, needs its socket here. Each path is absolute, and its true name goes
  into the profile, so `/tmp/x.sock` and `/private/tmp/x.sock` both work.
  Emacs refuses any path in the Emacs server's socket folder,
  `server-socket-dir`, however a symlink reaches it, so no candidate can
  drive this Emacs.
- `:env` lists `NAME=VALUE` entries, or is a function of the sandbox
  returning them. They win over the defaults.
- `:preflight` is a shell command run in the first candidate's worktree,
  confined to its sandbox, before logins are checked or any member
  starts. A failure, a run past
  `+agent-shell-pstack-panel-preflight-timeout` (600 s) or a change to
  the worktree refuses the arena with the command's last ten lines, so a
  missing dependency costs seconds rather than the candidates' budget. It
  runs only on this machine, so it cannot go with `:host`.

This configuration's own profile, in `modules/mod-ai.el`, shares
`elpaca`, lets candidates read the native code in `eln-cache`, and
preflights by loading the test harness. A candidate can then run most
tests, but not the full gate: about 90 tests need what a candidate must
not have, such as running `sandbox-exec` inside its own sandbox or
writing arena state outside its worktree.

Paths in `:shared`, `:private`, `:copy` and `:files` are relative to the
top level. Copied and generated files never reach a candidate's result.
Emacs checks the profile when a candidate is provisioned, and what its
functions return when the sandbox is built. A malformed value rejects the
arena with an error naming the key.

This hypothetical repository shares its vendored packages, copies its
generated `local.env`, points its build tool's cache at each candidate's
private temp folder, lets its language server write its own cache, and
lets `diff` write its randomly named temp files:

```elisp
(add-to-list
 '+agent-shell-pstack-arena-profiles
 `("~/src/widget/"
   :shared ("vendor")
   :copy ("local.env")
   :files ((".widgetrc"
            . ,(lambda (sandbox)
                 (format "cache_dir = %s/widget-cache\n"
                         (+agent-shell-sandbox-tmp sandbox)))))
   :write ("~/.cache/widget-lsp" (regexp . "^/private/tmp/diff\\."))
   :env ("WIDGET_TELEMETRY=0")))
```

To learn what a profile needs, run `M-x +agent-shell-pstack-arena-trace`
with the repository and a command such as its build or test. It
provisions one throwaway candidate with the current profile, as an arena
would, and runs the command there with the candidate's environment. The
sandbox runs in trace mode, which allows and reports every write and read
the candidate profile would refuse, so trace only commands you would run
unconfined. The trace buffer groups the reported
paths by operation, collapses crowded folders, and shows the exit status
and the output's last lines. `C-c C-k` stops the command, and killing the
buffer stops it too.

With a prefix argument, `C-u M-x +agent-shell-pstack-arena-trace` runs
the command under the candidate profile itself rather than in trace
mode, so a refused operation fails as it would in an arena. That proves
a profile works. The buffer shows the exit status, the output's last
lines, and what the profile refused, grouped the same way.

Either way the private folders and the worktree are
removed, even when the command left read-only trees such as Bazel's
outputs in them. A folder that cannot be removed is reported and the
rest of the cleanup still runs. The kernel drops
an occasional report, so trace again before trusting that a path is
absent.

#### On a remote host

A profile with `:host` runs the whole arena on another machine, such as
a Coder workspace. The candidates, their worktrees and the judge
stay there. `:host` is `(KIND . NAME)` for a kind registered in
`+agent-shell-arena-remote-host-kinds`: `(coder . NAME)` for the
workspace reached as `ssh coder.NAME`, `(ssh . HOST)` for a plain SSH
host, `(local . DIRECTORY)`, which runs the host's side as local
processes and serves the tests, or `(pod . SPEC)`, a Coder workspace
created for one delegate and deleted after it. Kinds with `:create`, such
as pods, are per job; Host kinds and Pods in
`docs/PSTACK-REMOTE-PROTOCOL.md` list them and what each refuses.
`:host-directory` names the repository's checkout on the host:

```elisp
(add-to-list
 '+agent-shell-pstack-arena-profiles
 '("~/src/big-repo/" :host (coder . "example-ws")
   :host-directory "~/src/big-repo"))
```

The rest of the profile travels with each job as plain data. Its
functions are called on the laptop against a stand-in sandbox whose
folders are `@ROOT@`, `@TMP@` and `@CONFIG@`, and the host fills in its
own. The host's setup writes `~/.local/share/pstack-arena/ready.json`,
which names its Emacs and adapters, and
`~/.local/state/pstack-arena-remote/runner-init.el`, which configures its
agents. A host without the first is refused.

The lead's request is the same, and so is its follow-up. The follow-up
adds one line naming the host. The panel moves through `preparing`,
`submitting`, `remote`, `fetching` and `finished`, and its members show
the states the host reports. The laptop:

- snapshots the base;
- keeps it under `refs/pstack-arena/<id>/base`;
- bundles it against a commit the host already has;
- extends a Coder workspace's stop time to cover the arena's deadline;
- uploads the job, polling every 30 seconds after that.

The results land in `refs/pstack-arena/<id>/<role>` in the lead's
repository, as local ones do. A base that changes Git LFS files is
refused. Arenas sharing a host checkout run one at a time.

Each remote arena keeps a record on disk. After Emacs restarts, the
library re-attaches to every arena that has not delivered its results.
It gives the follow-up to whichever shell resumes the lead's session.
`c` in the panels view cancels an arena, and so does ending the lead's
shell. A cancel captures what the candidates made and skips the judge.
Quitting Emacs leaves the arena running.

A host that stops answering for 15 minutes gets the lead an "unreachable"
follow-up. `M-x +agent-shell-pstack-arena-reattach` resumes polling it.
`x` and `M-x +agent-shell-pstack-arena-clean` clean both sides. See
`docs/AGENT-SHELL-PSTACK-ARENA-REMOTE.md`.

### Delegate panels

A delegate hands the whole task to one agent the lead picks. The agent
implements it, runs the tests and commits on a new branch,
`pstack/delegate/<panel-id>`. By default it runs unsandboxed, in its
agent's full-access mode from `+agent-shell-sandbox-agents`:
`bypassPermissions` for Claude Code and `agent-full-access` for Codex. It
then needs no sandbox backend, so it works on Linux and macOS alike, but
its repository needs a commit and no submodules, as an arena's does.

The repository's profile decides where and how it runs, once, when the
request arrives; see `+agent-shell-arena-git-delegate-options`. A profile
with `:host` runs its delegates on that host, as its arenas do;
`:delegate (:host local)` keeps them here. `:delegate (:sandbox t)`
confines a delegate to its workspace, here or on a shared host, and Emacs
makes its one commit; see below. A pod refuses a sandboxed delegate.
The agent-supplied request never
chooses any of this.

The request names exactly one member and no rubric or judge:

````
```pstack-panel
{"version":1,"shape":"delegate","brief":"Add rate limiting to the uploads
 endpoint and cover it with tests","timeout":2700,
 "members":[{"role":"rate-limit","agent":"codex"}]}
```
````

- `members` lists one member, on an agent in `+agent-shell-sandbox-agents`.
  Emacs rejects zero or several members, an agent without a full-access
  mode, and the arena fields `rubric`, `judge` and `judge_timeout`, each
  with a reason the lead can act on.
- `timeout` bounds the whole run, preparation included. It defaults to
  `+agent-shell-pstack-panel-default-delegate-timeout`, 2700 seconds, and
  is at most 3600, extended while a command runs as above.

A request found mid-turn waits for the lead's interrupted turn to end, as
an arena's does. The delegate's shell is hidden from `agent-shell-buffers`.
A permission request rejects and ends it, since its mode should never ask.

#### Isolation

By default the delegate gets a git worktree of its own under
`+agent-shell-pstack-arena-directory`, on its new branch at a snapshot of
the lead's working tree, taken as an arena's base is: staged, unstaged
and untracked files that are not ignored, after the lead's interrupted
turn has ended. So the delegate sees what the lead sees. A clean tree's
snapshot is `HEAD` itself; otherwise it is a commit on top of `HEAD`,
made with the arena's identity, and the lead's checkout, index and
stash stay as they were. The repository's profile provisions the
worktree as it would an arena candidate: `:shared` links, `:private`
and `:copy` clones, and the lead's own copies of the `:files` paths.

A repository too large for a second worktree can have the delegate work in
the lead's own checkout instead. Its profile in
`+agent-shell-pstack-arena-profiles` says so with `:delegate`, whose keys
are `:isolation`, `worktree` or `branch`, `:host`, only ever `local`,
`:sandbox`, `t` or `nil`, and `:link`, below; a key it does not know, or
names twice, is an error:

```elisp
(add-to-list
 '+agent-shell-pstack-arena-profiles
 '("~/src/big-repo/" :delegate (:isolation branch)))
```

Emacs then refuses a request while the checkout has changes, and lists up
to ten of them. A clean checkout switches to the delegate's branch until
the delegate finishes. Leave it alone meanwhile; the panels view and the
lead's mode-line help say so. When the delegate has finished, Emacs
switches the checkout back to the branch or commit it was on, but only if
the checkout is clean and still on the delegate's branch, and then forgets
the delegate's record. Otherwise it leaves the checkout where it is, keeps
the record and says why. Branch isolation is laptop-only: with an
effective host Emacs refuses it before making anything, and says to use
`:delegate (:host local)`.

#### Linked folders

A worktree has none of the lead's ignored folders, such as installed
packages, so a delegate's tests may not run there. `:delegate (:link
("DIR" ...))` names such folders, relative to the top level. Before the
delegate starts, Emacs symlinks each one the lead has from the lead's
checkout into the worktree, recording it in the manifest first. It
removes the links, never what they point at, before it collects what the
delegate left and before it cleans the workspace, so they never reach a
commit or the list of uncommitted paths. A sandboxed delegate may read
the linked folders but not write them.

The profile check is strict: each path is relative, without `..`, and
untracked and ignored by git in the lead's checkout. `:link` with
`:isolation branch` is an error, since the delegate then works in the
lead's checkout already, and a delegate on a host refuses it before
anything starts. Each link must be ignored as a symlink too, so a
`.gitignore` pattern with a trailing slash, such as `elpaca/`, which
matches only folders, fails the preparation; use `/elpaca` instead.

This repository ignores `/elpaca`, so to let delegates run its tests, add
its entry yourself:

```elisp
(add-to-list
 '+agent-shell-pstack-arena-profiles
 '("~/.emacs.d/" :delegate (:link ("elpaca"))))
```

#### Sandboxed delegates

With `:delegate (:sandbox t)`, the delegate runs as an arena candidate
does: its host login is admitted first, it gets the access token and no
refresh credential, and it writes only its workspace, its private folders
and the profile's `:write` paths. Its git metadata stays read-only even
where `:write` overlaps it: the worktree's `.git` pointer, its own git
directory and the common one, or the checkout's `.git` in branch
isolation. So it cannot commit, write a ref or change git config. Its
prompt tells it to leave its changes uncommitted and end its final
message with exactly one block:

````
```pstack-commit
{"version":1,"subject":"[uploads] Add rate limiting",
 "body":"Reject requests above the configured upload budget."}
```
````

Once every one of its processes has stopped, Emacs makes at most one
commit of the workspace, through a private index, as the laptop user's
git identity: `user.name` and `user.email` as the lead's repository
reads them, conditional includes and all, never the environment's
`GIT_AUTHOR_*`, the host's, or the arena's. Both author and committer
are that identity, the message is the block's subject and body as given,
and nothing is signed or appended. A request is refused before anything
starts when that identity is missing or holds `<`, `>` or control
characters.

The block must close the final response of a turn that completed: the
report is written with a `ROLE.final.json` marker holding its hash, and a
partial, cancelled or timed-out response never proposes a commit, even
when it holds a block. Duplicate or unknown keys, a multi-line subject,
control characters, trailers such as `Co-authored-by:` and messages over
64 KiB are refused too. Then, or when its processes could not be shown to
have stopped or its branch moved, the follow-up says `No commit created`,
why, and where the changes stay. A tree identical to the start makes no
commit.

The commit is journaled in the manifest: its parent, tree, message,
identity and dates are saved before it is made, its id before the branch
moves to it by compare-and-swap. Collecting again after a crash reuses or
remakes the same commit, so a delegate never gets two, and a branch that
moved meanwhile is left alone.

#### On a remote host

A delegate whose profile names a shared `:host` runs there in a worktree
of the host's checkout, on `pstack/delegate/<panel-id>` at the same
snapshot of the lead's working tree a local worktree gets, which reaches
the host in the job's base bundle. A pod, a host made for one job, works
differently: it starts from the lead's `HEAD`, which must already be on
`origin`, so your uncommitted changes stay behind, and it refuses arenas
and sandboxed delegates; see Pods in `docs/PSTACK-REMOTE-PROTOCOL.md`.
The job travels as an
arena's does, through the same submit, poll, fetch and clean calls; see
`docs/AGENT-SHELL-PSTACK-ARENA-REMOTE.md`. The host's readiness file must
list the capability `"delegate":1`.

An unsandboxed remote delegate uses the host's own agent logins and
commits itself, with `GIT_AUTHOR_*` and `GIT_COMMITTER_*` naming the
laptop user's identity in its shell's environment. A sandboxed one runs
in the host's sandbox, and the host's runner makes its one commit as
above, as the laptop identity the job carries. When the delegate ends,
its branch comes back as `refs/heads/pstack/delegate/<panel-id>`,
checked against the report and the start, and never over a branch of
that name already here at another commit. Its commits are listed from
the fetched tip.

The panels view shows where it runs, its branch and its workspace on the
host. Its member line opens a read-only transcript with `RET`, even after
it finished: a bounded record of its agent text, tool calls and
lifecycle notices, fetched by the same polls, which come every five
seconds while the transcript is shown. `gr` there polls now and `q` closes
it. It is text, never a shell: nothing there reaches the agent. A
`Report:` line opens the saved final report.

#### The panels view

The delegate's line in `C-c P` shows its shell, and `RET` opens it, live,
while it runs; a remote delegate's opens its transcript instead. `c` cancels it. A worktree delegate's line shows its
workspace, and once it has finished, `x` removes the worktree. A
branch-mode delegate's line shows the checkout's state, and `x` switches
the checkout back if Emacs could not, then forgets the record. Once it has
finished, `RET` on the delegate opens its report, whose walkthrough
citations are links into the result commit; see
[Walkthroughs and code links](#walkthroughs-and-code-links).

Cleaning then deletes the delegate's branch, but only when the branch your
checkout is on has every commit the delegate's branch has since its base,
by ancestry, as after a merge, or as an equal patch by `git cherry`, as
after a rebase or cherry-pick, and no worktree has it checked out. A merge
commit counts only by ancestry. A branch with any other commit stays, and
the cleanup message says why: how many of its commits your branch lacks,
or where it is checked out.

#### The follow-up

The brief tells the delegate not to end its turn while a command it
started is still running. When its turn completes anyway with such a
command running, Emacs asks the same shell once to wait for its commands
and end its turn again with its report, and kills nothing. A command
counts as running when one of the delegate's execute tool calls since the
brief ran it: a process the drive library's walk of the adapter's tree
and process groups finds whose own command, past a shell's `-c` or Claude
Code's eval wrapper and an interpreter such as node, is that tool call's
command from start to end, or, for a process other than a shell, one of
its simple commands, as a background piece or a link of a chain is; and
that process's descendants. A process that merely contains a tool call's
command, such as a shell piping a hook's input, never counts. MCP servers,
hooks, execution hosts and anything else not traceable to a tool call
never count either, though Emacs still stops them with the delegate.

On a second turn end with commands still running, Emacs polls every three
seconds until all have exited, within the existing timeout and deadline.
It then sends one message naming those commands and asking the delegate
to read their output and report. The next turn settles as usual. If that
turn leaves commands running, the follow-up names them. Settlement and
panel completion cancel the polling timer. A remote delegate's runner
does the same on its host.

Once the delegate's turn ends, times out or is cancelled, Emacs stops its
adapter's processes and process groups, never a whole directory's, then
lists the branch's commits since the commit it started from. The lead gets
one follow-up:

```
pstack panel 3f9a0cd2e701 (delegate) has finished: rate-limit (codex): done.
Branch: pstack/delegate/3f9a0cd2e701, 2 commits since <start>, the commit it started from:
  d4e5f6a7b8c9 Add a token-bucket limiter for uploads
  00aa11bb22cc Add limiter tests
Workspace: ~/.local/state/pstack-arena/3f9a0cd2e701-7e2b9a04/rate-limit
Report:
...
To review: git log <start>..pstack/delegate/3f9a0cd2e701
To merge: git merge --ff-only pstack/delegate/3f9a0cd2e701, or push it and open a pull request.
```

A delegate that started from a snapshot of uncommitted work says so in a
`Started from:` line naming the snapshot commit and the `HEAD` under it.
Its review lines then separate the delegate's own commits,
`git log <snapshot>..<branch>`, from everything including the snapshot,
`git log <head>..<branch>`. Merging the branch also brings the snapshot
commit, so the follow-up says to commit your own work first or rebase
the delegate's commits onto yours with `git rebase --onto`.

A branch-mode follow-up says instead whether Emacs switched the checkout
back. A sandboxed delegate's says whether Emacs made its commit, and if
not, why. A remote delegate's names where it ran, its workspace on the
host and the uncommitted paths left there, apart from the branch, and
says when the branch could not be brought back here. A pod delegate's
`Started from:` line names your `HEAD`, which it started from, and says
your uncommitted changes were not included. A timeout or a cancellation keeps every commit the delegate made. A
worktree's uncommitted changes are named, since cleaning the workspace up
loses them.

A delegate that made no commits leaves an empty branch. Emacs deletes it
when the branch still points exactly at the commit the delegate started
from and no worktree has it checked out, and the follow-up says so in
place of the review and merge lines. A branch-mode delegate's branch goes
once the checkout is back; a worktree delegate's stays with its worktree.
When preparation fails after the branch was made, Emacs discards what it
made, deletes the branch under the same rules, and the rejection says
so. A branch with commits of its own, or one moved since the start, always
stays.

#### Walkthroughs and code links

Every code-writing contract, the delegate's, the sandboxed delegate's and
the arena candidate's, asks the member to end its report with a
`## Walkthrough` section that lets a reviewer decide whether the change
does what was asked, is sound and fits the architecture. It has three
parts:

| Part | What it holds |
| --- | --- |
| Does what was asked | A table with one row per requirement in the brief, in the brief's words: what now happens and its evidence (a named test, a command and its output, or none). Then what was added, dropped or changed from the brief, and why. |
| Soundness | A table of the ways the change could go wrong, what happens in each, and whether a test covers it. Then what was not verified. |
| Fit | The existing code it reuses; the state, files, keys or hooks it adds; the conventions it follows or bends; and what the next maintainer inherits. |

Each claim cites a `path:line` (or `path:line-line`) whose path is from
the repository root and whose line is in the result commit, or in the
tree left behind for a sandboxed delegate or arena candidate, marked
`(recorded)` when the brief or user asked for it and `(inferred)`
otherwise. A sandboxed delegate puts the walkthrough before its
`pstack-commit` block.

The delegate's and arena's triage lines ask the lead to check the
walkthrough before handing the result to the user: confirm every claim
against the code and tests, mark each it could not confirm, add any way
the change could go wrong that the walkthrough missed, and end with a
verdict, land or fix first and why. A delegate's lead then waits for
the user's go before merging.

When a delegate or arena panel finishes, Emacs writes
`var/pstack-panels/<panel-id>/<role>.result.json` beside each report
whose member has a result commit: the repository's common git directory
and top level, the base, the result commit (a delegate's branch tip, a
candidate's captured commit), the role's worktree or checkout when it had
one, and for a result from a host the absolute path of the laptop's
results bundle and the ref inside it. A member without a commit, such as
a judge or a delegate that committed nothing, gets none.

Visiting such a report, with `RET` in the panels view or any `find-file`,
turns on `+agent-shell-pstack-walkthrough-mode`. It makes each
`path:line` whose path is in the result commit's tree a button with the
`+agent-shell-pstack-walkthrough-link` face, which inherits `link`. The
tree comes from `git ls-tree -r --name-only` once per commit. `RET` or a
click opens the file at that line, in another window, with `find-file`, so
it gets its usual major mode and eglot. A commit the repository lacks is
first fetched from the results bundle into
`refs/pstack/review/<panel-id>/<role>`; when no bundle holds it either,
the link fails with a user error naming the panel and role. Then the
first case that applies decides where the file opens:

| Case | Where the file opens |
| --- | --- |
| The lead's checkout has the file, identical to the commit's in the index and the work tree (`git diff --quiet COMMIT -- PATH`, with and without `--cached`) | the lead's checkout, with no switch: a merged result, or a file nobody changed |
| The role's worktree still exists, holds the file, and its `HEAD` is the commit | the role's worktree |
| Otherwise | the lead's checkout, after you agree to switch it to the result |

Switching asks first, naming the checkout, the result and what the
checkout is on now:

```text
Switch ~/src/big-repo from main to panel 1a2b3c4d5e6f's builder result 9f8e7d6 (branch pstack/delegate/1a2b3c4d5e6f)? (yes or no)
```

It switches to a local branch whose tip is exactly the commit and that no
worktree has checked out, preferring `pstack/delegate/<panel-id>`, and
otherwise detaches at the commit, with `git switch` under
`core.hooksPath=/dev/null` as the arena code runs git. Unmodified buffers
whose files changed are reverted, and the message says how to return:
`~/src/big-repo now shows panel …'s builder result 9f8e7d6; M-x
+agent-shell-pstack-walkthrough-return returns it to main`. Answering no
changes nothing. A checkout already at the commit opens the file without
asking.

Before asking, it refuses with a user error when the checkout cannot
switch safely:

| Refusal | Message |
| --- | --- |
| Tracked files have uncommitted changes (untracked files do not count) | `~/src/big-repo has uncommitted changes to tracked files: lisp/a.el; commit or stash them first` |
| A rebase, am, merge, cherry-pick or revert is in progress (`rebase-merge`, `rebase-apply`, `MERGE_HEAD`, `CHERRY_PICK_HEAD`, `REVERT_HEAD` or `sequencer` under `git rev-parse --git-path`) | `~/src/big-repo has a merge in progress; finish or abort it first` |
| No repository or bundle holds the commit | `Panel <id>, role <role>: result <commit> is gone: …` |
| An unfinished delegate panel works in the checkout with branch isolation | `Panel 1a2b3c4d5e6f has a delegate working in ~/src/big-repo; wait until it finishes` |
| A live agent shell whose directory is the checkout or inside it, a lead or a member, is not idle (`agent-shell-status` is not `ready`) | `*Claude Code @ big-repo* is working in ~/src/big-repo; wait until it is idle` |

Switching under a working agent would make its running tests mix two
versions and put its next commit on the result. When the shells there are
all idle, the prompt gains a line above the question naming them:

```text
*Claude Code @ big-repo* works in ~/src/big-repo and will see the result's files until you return.
```

One result is reviewed at a time per checkout. Before switching, Emacs
records where the checkout was, its branch or, when detached, its commit,
in `var/pstack-walkthrough-review.eld`
(`+agent-shell-pstack-walkthrough-review-file`), keyed by the checkout's
true name. Switching a checkout under review to another result keeps that
first place, so returning always goes back to where you started.

`M-x +agent-shell-pstack-walkthrough-return` switches the checkout back to
the recorded place and forgets the record, with the same refusals for
uncommitted tracked changes, operations in progress and agents working
in the checkout. Called from a
buffer in a checkout under review, it returns that checkout; otherwise it
asks which one, and says `No checkout is switched to a walkthrough result`
when there is none. A checkout already back on its place, or gone, just
loses its record. While a checkout is under review, the panels view shows
one line below its summary, and `R` returns it:

```text
pstack panels · 1 done
◆ REVIEWING  ~/src/big-repo shows panel 1a2b3c4d5e6f's builder result 9f8e7d6 · R returns it to main
```

When the checkout has since moved, the line says what it is on instead.

Switching `~/.emacs.d` itself changes this configuration's files on disk
under the running Emacs until you return: the running Emacs keeps the
code it loaded, but anything loaded later, such as a deferred package's
configuration or a restart, reads the result's files. Return before
restarting Emacs unless you mean to try the result.

Each followed link appends `(TIME PANEL ROLE PATH)` to
`var/pstack-walkthrough-opens.eld`,
`+agent-shell-pstack-walkthrough-opens-file`, so opens can be counted.

`x` and `D` remove a panel's `refs/pstack/review/<panel-id>/` refs along
with its workspace; a panel with no workspace left, such as a branch-mode
delegate whose checkout came back, offers `x` to remove its review refs
alone. No review creates a worktree.

#### Recovery

Every delegate keeps a manifest under `+agent-shell-pstack-arena-directory`.
A branch-mode manifest records where the checkout was before Emacs switched
it, and is written before the switch and again after Emacs tries to switch
back. If Emacs exits while a branch-mode delegate runs, the next Emacs lists
it in `C-c P` as interrupted, and `x` returns the checkout under the same
rules. Returning it twice does nothing the second time. A record whose
checkout came back is gone, so `C-c P` lists only the ones still left on
the branch. A process that outlived the delegate's stop also keeps the
checkout on the branch, and the panels view names it.

A remote delegate's runner never runs the delegate twice. Before the
adapter starts, the runner writes a launch record: on a systemd host, the
adapter runs in a transient scope of its own,
`pstack-delegate-<job>-<role>`, which stopping ends with every process in
it; elsewhere the record holds the adapter's pid and start time. A
restarted runner stops what the record owns, marks an unfinished
delegate as interrupted, and collects; a saved final response with a
matching marker still gets its commit. When the writers cannot be shown
to have stopped, the work stays, nothing is committed, and the host's
repository lock stays quarantined until someone looks.

`lisp/+agent-shell-drive.el` holds the session start, delivery and event
watching.

## Layer 3: views

In this configuration, `SPC l` (insert: `C-SPC l`) and the normal/motion
local leader `,` in agent-shell, Plans, Panels, egress, trace and remote
transcript buffers share these suffixes:

| Action | Global | Local |
| --- | --- | --- |
| Switch shell | `SPC l b` | `, b` |
| List plans | `SPC l l` | `, l` |
| Show panels | `SPC l p` | `, p` |
| Summarize egress | `SPC l g` | `, g` |
| Trace a command | `SPC l t` | `, t` |

In an agent shell, `, s` toggles pstack mode, `, m` refreshes Mermaid
and `, r` refreshes pstack cards. The existing `C-c p`, `C-c P` and
`C-c L` also work in insert state. In the egress view, `e` exports and
`gr` refreshes. `SPC .` toggles agent-shell from anywhere with a leader.

`C-c P` in an agent shell runs `+agent-shell-pstack-panels`, from
`lisp/+agent-shell-pstack-panels.el`, which loads magit-section when the view
first opens, and follows `docs/UI-GUIDELINES.md`, whose reference sketch it
is. Its first line counts the panels by status, a line per checkout
switched to a result for review follows, and the one Actions block
below it names the view's keys. Every panel since Emacs started is a card
after a rule, the most urgent first: unread (its follow-up reached the lead
and you have not looked since), failed with its kind, on host, judging,
running, finishing, cancelled, then done. A card's heading shows the state
as a glyph and a word, then the shape, lead and age. Below it are the
members, one line each with role, agent and state, and detail lines with
dim labels: a member's plan progress (`RET` opens its card in the agent
plans view), a delegate's branch, a candidate's capture, reports, errors
and notes on commands left running; the workspace, arena folder or checkout,
and a remote one's host; and the follow-up, folded to its first two lines.
Below the panels it lists each branch-mode delegate an earlier Emacs left
unreturned.

`TAB` cycles a section as Magit does (folded, children folded, everything
open), `n` and `p` move between sections and `M-n` and `M-p`
between those at the same level. `?` lists the keys acting at point. `RET`
visits the lead from a panel, the live shell, transcript or report from a
member, the folder from a workspace and the whole follow-up from its
section; a line naming a report, checkout, shell or plan visits that. A
delegate's or candidate's report opens with its walkthrough's `path:line`
citations as links into the result commit, opened in the lead's checkout
after offering to switch it to the result when no checkout shows the
file as the result has it; see
[Walkthroughs and code links](#walkthroughs-and-code-links). `R` switches
a checkout under review back. `c` cancels
an unfinished panel and `x` cleans up a finished arena or delegate, with
its review refs. `D`
forgets every finished panel whose follow-up was delivered; panels still
holding a workspace, checkout or branch record are listed in one question,
then cleaned as `x` would and forgotten, or kept. Reports stay on disk. `gr`
redraws, as every panel change does, keeping each window on its section
and column and keeping what was folded. The decision trail is planned.

If a lead's latest turn contains a block that starts no panel, `C-c P`
shows a **Last request** section with the outcome. Press `l` there or in a
panel to run `+agent-shell-pstack-panel-log` for its lead. You
can also run the command from the lead shell. The read-only log shows the
last 50 handled events per lead, newest first, with time, session, final
text length, whether it ends in a fenced block, and the outcome or error.
It records when a split final part was recovered from the whole turn.
The log stays in memory and retains at most 200 characters of message text
and 200 characters of the block's first line per event. Request errors
also appear in `*Messages*`.

While a lead waits on a panel, its status reads `panel (1/3)`, the settled
and total member counts, in its mode line, header, busy indicator and the
shell switcher, until it starts the follow-up. Hovering the mode-line item
lists each member's role, agent and state, and `mouse-1` opens the panels
view. No status names a panel id.

Member shells stay out of `agent-shell-buffers`, so
`agent-shell-switch-buffer` and project reuse through `SPC p a` never offer
them. Reach them from the panels view.

### Agent plans

`C-c L` in an agent shell opens `+agent-shell-plans`. The capital `L`, for
the list of plans, is free in agent-shell and this configuration. It sits
alongside `C-c P` and avoids agent-shell's existing control chords.

The summary counts plans by state (working, pending, done) and the live
shells without one, panel members included. Only shells with plans get cards. Working plans come first, then
pending and completed plans, with the latest update first within each state.
Each heading shows the state, shell name, completed and total entry counts,
and the current step. Cards start folded. `TAB` reveals the first five
entries and a folded `… N more` section for the remainder. Each entry shows
its state and text, including Codex's `step` entries.

Above the cards, a Documents section lists plan documents: each `.md` or
`.org` file in a topic folder one level below a directory in
`+agent-shell-plans-directories`, by default `plans/` under
`+private-config-directory`. A missing directory is skipped. Documents are
grouped by topic folder, one card per project, newest first:

```text
Move to the new parser  ⚠ 2 COPIES · 2 docs · private · 3d ago
    Every caller moves to the new parser before the old one is deleted…
  Parser migration plan · 3 of 40 done · 3d ago
  Callers still on the old parser · 3d ago
```

The heading names the project from its folder, warns about numbered copies
such as `plan.v2.md` (which are not listed), counts documents, names the
repository when more than one is shown, and gives the newest document's
age. Beneath it, folded, is the main document's description (README, then
design, plan, rationale). Each document row shows its title (the first
Markdown `#` heading, else the Org `#+title` or first headline, else the
file name), how many of its `- [ ]` and `- [x]` tasks are done when it has
any, and the age of its last commit in its own repository, or `not
committed`. A row folds its description and its file. A description is
the paragraph that starts `Summary:` (`#+summary:` in Org), else the first
paragraph that is not a heading, table, list, code or a line such as
`Status: draft`. Every render runs at most one `git log` per document, and
reuses a document's details while its modification time and its
repository's HEAD reflog are unchanged; `gr` rereads every document. There
are no file watchers.

`RET` visits the shell or document. `TAB` cycles the section at point as
Magit does: folded, then open with its children folded, then everything
open. `n` and `p` move between sections, `gr` refreshes, `q` quits, and `?`
lists the keys at point. Redraws keep point, window positions, and folds.
ACP plan updates replace the shell's stored plan and debounce redraws. Killing a shell forgets its plan. Over ACP neither agent has
a plan tool by default, so neither sends plans. `modules/mod-ai.el` turns
them on: `CLAUDE_CODE_ENABLE_TODO_TOOLS=1` in
`agent-shell-anthropic-claude-environment` gives Claude Code `TaskCreate`
and `TaskUpdate`, and `CODEX_CONFIG` in
`agent-shell-openai-codex-environment` enables Codex's `update_plan`
(`tools.update_plan.enabled`). Each adapter reports its tool's calls as
plan updates. A shell started before these were set has no plan tool until
it restarts. Recording starts when
agent-shell loads; Magit sections load when the view first opens.

A plan proposed for approval gets a card too. Codex's plan mode (`/plan`)
ends its turn with a permission request, "Implement this plan?", whose
raw input is the plan's markdown; agent-shell shows it as "Proposed plan".
The view keeps the latest proposal per shell as a folded `Proposed plan`
section headed by its first line. Its card reads `◆ NEEDS YOU` and comes
first until you answer, then `✓ APPROVED` or `↺ REVISING` by the kind of
option you chose, unless the shell's plan entries say more. codex-acp
streams the plan as `plan_update` only to a client that declares
`clientCapabilities.plan`. acp.el does not, so the plan also arrives as
ordinary message text, and declaring it would change every Codex shell.

## Differences from upstream

These are deliberate, measured against pstack 0.15.48:

- `how` may have up to four members, and its lead writes the explanation
  from their reports; upstream starts one explainer and presents its
  output lightly edited.
- `why` and `reflect` fan out to members; upstream has the lead do the
  work itself. Each member brings another agent's view, which upstream's
  lead alone cannot.
- `swarm` workers only read, with no race or best-of selection, and at
  most eight.
- An arena takes at most four candidates.
- The arena judge's vendor is not checked, by the operator's decision
  (2026-11-25); do not add a check. Upstream wants a judge from another
  model family than the lead's. What matters here is that the judge is
  never the agent that wrote the code, and it is not: it always runs in a
  fresh read-only session of its own. It prefers an agent other than the
  lead's and may run the lead's when no other can. Give it a different
  `model` to vary the family.
- A refused or failed turn is continued in the same shell, not handed to a
  fresh agent, so the member keeps the work it had done.
- Members keep their MCP servers; see
  [Keep members read-only](#keep-members-read-only).

## Non-goals

- Reimplementing playbooks in Elisp.
- Routing every session into poteto-mode automatically. Upstream keeps it
  opt-in.
