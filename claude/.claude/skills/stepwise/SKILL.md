---
name: stepwise
description: Execute a plan one change at a time, opening a diff review (revdiff, Orca's diff view in Orca, or magit in Emacs agent-shell) after each change. A clean review commits the change and moves on; annotations get addressed and the same change is re-reviewed. Use when the user types /stepwise or asks to execute a plan with a diff review of each change.
argument-hint: 'optional: path to a plan file'
---

# Execute a plan, reviewing each change in a diff view

Running this skill is the user's approval to commit each change they pass in review. Nothing else is committed or pushed.

## 1. Set up

- Plan: the file in the args, else the plan agreed in this conversation (or the latest in `~/.claude/plans/`). If unclear, ask.
- Must be a git repo with a clean working tree; if dirty, ask whether to commit, stash or stop. If on the default branch, create a branch first.
- Split the plan into small, independently reviewable changes, each one commit. Show the numbered list in one short message, then start without waiting.

## 2. For each change N of M

1. Implement only that change. Run fast, relevant checks (typecheck, the touched tests) if the project has them.
2. Write `<scratchpad>/stepwise/desc.md`: `# N/M: <title>`, what changed and what to look at, check results, and on a re-review, how each annotation was addressed (answer any questions here).
3. Open the review on the uncommitted changes (see **Launching the review**) and wait for it to finish.
4. **No annotations:** `git add -A && git commit -m "<concise message>"` (no Claude attribution), then the next change.
5. **Annotations:** address every one. Code directives: change the code. Questions (`??`, or starting with explain/why/what/how/clarify): answer in `desc.md`, changing code only if the answer shows it's needed. Then go back to step 2 for the same change. Never move on or commit until a review finishes with no annotations.

If the user says stop, stop and leave the current change uncommitted. When all changes are done, list the commits in one line each.

## Launching the review

### Orca (`ORCA_AGENT_SESSION_ID` set)

Use Orca's diff view instead of revdiff; `desc.md` isn't needed.

```bash
orca file open-changed --mode diff --worktree active --focus --json
```

Post the `desc.md` content (title, what to look at, check results, how annotations were addressed) as your message, ending with: "Add notes in the diff and send them here, or reply `ok` to commit." Then end your turn and wait.

- Reply is an approval (`ok`, `lgtm`, `next`, `commit`) with no notes: clean review.
- Reply contains notes (from Orca's "Send to" menu, or typed): annotations.

### Emacs agent-shell (`CLAUDE_CODE_EXECPATH` contains `claude-agent-acp` and `emacsclient -e t` succeeds)

Use magit instead of revdiff; `desc.md` isn't needed. The user commits in magit, so skip step 4's `git commit`. Stage everything and open a commit buffer (magit shows the staged diff alongside) with your proposed message:

```bash
git add -A && emacsclient -e "(let ((default-directory \"$PWD/\")) (magit-commit-create '(\"--edit\" \"-m\" \"<concise message>\")))"
```

Wait for the commit in a background Bash (`run_in_background: true`):

```bash
h=$(git rev-parse HEAD); while [ "$(git rev-parse HEAD)" = "$h" ]; do sleep 2; done
```

Post the `desc.md` content as your message, ending with: "Commit in magit (`C-c C-c`) to approve, or abort (`C-c C-k`) and send notes here." Then end your turn.

- Background wait finishes: clean review, move on.
- Reply contains notes: annotations. Stop the background wait first.

### herdr-app (`HC_TERMINAL_ID` set and `herdr-app status` succeeds)

The plugin launcher doesn't support herdr-app, so open a tab directly:

```bash
d=<scratchpad>/stepwise; rm -f "$d/out.md" "$d/done"
argv=$(jq -cn --arg d "$d" '["sh","-c","revdiff --untracked --description-file=\"$1/desc.md\" -o \"$1/out.md\"; touch \"$1/done\"","sh",$d]')
SP=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[] | select([.tabs[].terminals[].terminal] | index($t)) | .id')  # this agent's space, not the focused one
herdr-app do tab.new --space "$SP" --name "review N/M" --folder "$PWD" --argv "$argv"
```

Note the `tab` id from the output, then wait in a background Bash (`run_in_background: true`):

```bash
while [ ! -e '<d>/done' ]; do sleep 2; done
herdr-app do tab.close --id '<tab>' --confirmed true >/dev/null 2>&1 || true
cat '<d>/out.md' 2>/dev/null
```

Tell the user in one line that change N/M is open in revdiff. Non-empty output means annotations.

### Elsewhere

Use the revdiff plugin's launcher exactly as its skill's Step 2 describes (resolve `launch-revdiff.sh`, then run it with `--untracked --description-file=<d>/desc.md` and the maximum Bash timeout). Exit `10` with output means annotations; exit `0` with no output means a clean quit. On a timeout, follow that skill's Step 3 fallback.
