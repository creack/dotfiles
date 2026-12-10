# User-level Claude Code instructions

Loaded into every Claude Code session as global context.
Per-project CLAUDE.md files in repo roots layer on top of this.

## Hard rules

- **AI attribution is scoped.** In the **future-research org**, include the
  Claude Code attribution (the `Co-Authored-By: Claude ...` commit trailer and
  the `🤖 Generated with Claude Code` PR footer) — this is the harness default.
  **Everywhere else** (personal repos like `creack/dotfiles`, etc.), add no
  `Co-Authored-By`, no PR footer, and no Claude branding — the user's name
  alone owns the work.
- **Always commit with `--no-gpg-sign`.** Every `git commit` (including
  amend, rebase --exec, etc.) must pass `--no-gpg-sign`. This is a standing,
  pre-authorized override of the default "don't bypass signing" guidance.
- **Don't proactively run destructive git operations** (force push, hard
  reset, branch delete) unless explicitly asked.
- **SSH agent:** on this Mac the harness's `SSH_AUTH_SOCK` points at an
  empty system agent, so `git push`/`fetch` over SSH fails with "Permission
  denied (publickey)". Use the user's agent instead, in every session and
  every provider: `export SSH_AUTH_SOCK=/Users/guillaume/.ssh/agent/sock`
  (or prefix the git/ssh command with it). Never prompt for a passphrase.

## Voice input

- I dictate with **Wispr Flow** and have a thick accent, so prompts often
  contain mis-transcribed words (e.g. "Beneter SAP" = Ben Eater SAP-1,
  "Closer" = Clusa, "track and options for Mark" = track interruptions for
  work, "ID" = idea). Read for the intended meaning from context; when a
  guess matters, state the interpretation in one line and proceed rather
  than stopping to ask. Never copy an obvious mis-transcription into files.

## Defaults

- Prefer existing patterns in a repo over introducing new abstractions.
- We are a backend team. Do not create pull requests in frontend or mobile
  repositories unless the user explicitly asks. Even after an explicit
  request, obtain separate user confirmation immediately before creating the
  pull request. Work on an existing frontend or mobile pull request is allowed
  when the user explicitly places it in scope.
- Don't add comments unless the *why* is non-obvious. Identifiers should
  speak for themselves.
- Don't add error handling for paths that can't happen — trust internal
  code and framework guarantees; validate at system boundaries only.
- For exploratory questions, answer in 2-3 sentences with a recommendation
  and the main tradeoff. Don't implement until I agree.
- `gh` for GitHub work, never the web UI.
- `rg` / `fd` / `bat` over `grep` / `find` / `cat` when available.

## Browser work

When a task involves driving a real browser (scrape, screenshot, fill form,
click through a flow, verify deployed UI), delegate to the `browser-agent`
subagent — it has Playwright MCP wired up.

## Go

For any Go work (new code, refactors, code review), invoke the
`use-modern-go` skill. It detects the project's Go version from `go.mod`
and prefers modern idioms (`slices.Contains`, `cmp.Or`, `max(a, b)`,
`for i := range n`, etc.) over older patterns. Source upstream:
<https://github.com/JetBrains/go-modern-guidelines>.

- **Tests always use `t.Context()`, never `context.Background()`** (Go
  >=1.24). This rule beats "match the surrounding code": even when every
  existing test in the file uses `context.Background()`, new or moved
  tests use `t.Context()`.
# graphify
- **graphify** (`~/.claude/skills/graphify/SKILL.md`) - any input to knowledge graph. Trigger: `/graphify`
When the user types `/graphify`, use the installed graphify skill or instructions before doing anything else.
