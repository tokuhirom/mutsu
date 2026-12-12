# Agent guidance follows the remote container's REST-only `gh`

Remote Claude Code containers now ship an authenticated `gh`, but the session proxy refuses every
GraphQL request, so `gh pr`, `gh issue` and `gh label` fail with HTTP 403 while `gh api` (REST),
`gh run` and `gh workflow` work. `AGENTS.md`, `docs/agent-environments.md` and the skills still
said a remote container had no `gh` and pointed at GitHub MCP tools most sessions do not have, and
told agents to tell the environments apart with `command -v gh`, which no longer works.

- `docs/agent-environments.md` maps every local `gh pr`/`gh issue` command to its `gh api` REST
  form (PR creation, merge state, auto-merge through the `…/ccr/auto_merge` route, labels,
  comments, search, sub-issues) and detects a remote session with `$CLAUDE_CODE_REMOTE`.
- `scripts/next-issue` falls back to the REST `issues` endpoint when GraphQL is refused, reading
  each issue's parent from `parent_issue_url`, so the lane report works remotely without a
  hand-saved `--input` dump.
- Every skill under `.agents/skills/` is symlinked into `.claude/skills/`, so Claude Code lists
  and auto-loads them instead of only the one skill that lived there.
- Five skills the maintainer no longer wants agents to follow are removed: `roast-triage`,
  `rakuast-implementation`, `ecosystem-dist-fix`, `ecosystem-dist-queue` and
  `ecosystem-cluster-filing`. Their one tool, the distribution checkout helper, moves to
  `scripts/checkout-dist.py`, and the docs that pointed at the skills now point at the scripts.
- Stale references are fixed: `AGENTS.md` drops the note on how Claude Code picks between
  `CLAUDE.md` and `AGENTS.md`, its pipeline line names the RakuAST frontend, the gate is the quick
  profile in both environments, and broken paths in the remaining skills (`str_scan.rs`, relative
  doc links) point at real files.
