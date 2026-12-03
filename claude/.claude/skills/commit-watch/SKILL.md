---
name: commit-watch
description: Watch the current branch for new commits by the user and review each one as it lands, offering pragmatic improvements and sending a desktop notification when feedback is ready. Use when the user types /commit-watch or asks to watch/review their commits as they make them.
---

# Commit watch

## 1. Start watching

Run the watcher with Monitor (from the repo root):

- `command`: `~/.claude/skills/commit-watch/watch-commits.sh [start-sha]`
- `timeout_ms`: `1800000`
- `description`: `new commits on <branch>`

Tell the user in one line that you're watching `<branch>`.

Each `commit <sha>` line is a new commit to review. Commits arriving within a few seconds of each other: review together.

When the monitor expires, re-arm it immediately, passing the last commit SHA you saw (or HEAD at start) as `start-sha` so nothing is missed. Stop when the user asks, or if the user switches branch for good.

## 2. Review each commit

- `git show <sha>` for the diff and message; read surrounding code only where needed to judge a change.
- Apply the repo's AGENTS.md / CLAUDE.md code review guidance.
- Focus on what matters: bugs, missing edge cases, error handling, null safety, security/PII in logs, missing tests, needless complexity, and clear simplifications.
- **Don't be pedantic.** Skip style, lint, naming nitpicks, and personal preferences. If it wouldn't be worth a PR comment, leave it out. Zero findings is a fine result.
- Never edit files or commit, even if asked about a suggestion. Discuss it instead.

## 3. Report

Print to the terminal:

~~~
### <short-sha> <subject>
1. **<file>:<line>** — <issue>. <suggested fix, with a small snippet if it helps>
~~~

Most important first, at most ~5 items. If nothing's worth raising: `### <short-sha> <subject> — LGTM`.

Don't offer to apply suggestions or end with any call to action. The user applies changes themselves.

## 4. Notify

Always send a desktop notification after each review:

~~~bash
notify-send -a "Claude" -u normal "Commit review: <short-sha>" "<N suggestions — top one in a few words>"
~~~

Use `-u low` and `"LGTM"` as the body when there are no findings. Keep the body under ~100 characters.
