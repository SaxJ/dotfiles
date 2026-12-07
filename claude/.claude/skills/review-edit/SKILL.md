---
name: review-edit
description: Run /code-review, write the findings to a markdown file, and open it in neovim in a new Orca, herdr-app or herdr tab so the user can edit the comments before they're used. Use when the user types /review-edit or asks to review then edit the review comments in nvim/herdr/Orca.
---

# Review, then edit in neovim

Args are passed straight to `code-review` (e.g. `high`, `high 9657`).

## 1. Run the review

Invoke the `code-review` skill via the Skill tool with the user's args. Do not pass `--comment` or `--fix`. It runs in the background; wait for its result notification. Never invent findings.

## 2. Write the comments file

Write `<scratchpad>/review-comments.md`, one section per finding, most severe first:

```markdown
<!-- Edit freely. Delete a section to drop it. Save and quit (:wq) when done. -->

## 1. path/to/file.ts:42
[BLOCK] One-line comment as it would be posted.

Failure: concrete scenario.

## 2. ...
```

Use the AGENTS.md tone markers (`[BLOCK]`, `[WDYT]`, `[Nit]`, …). Keep each comment terse. If there are no findings, say so and stop.

## 3. Open neovim in a tab

Pick the first that applies; if none, tell the user the file path and stop.

### Orca (`ORCA_AGENT_SESSION_ID` set)

```bash
rm -f '<file>.done'
orca terminal create --worktree active --title review-comments --focus --json \
  --command "nvim '<file>'; touch '<file>.done'; exit"
```

Note the terminal handle from the JSON, then start a background Bash (`run_in_background: true`):

```bash
while [ ! -e '<file>.done' ]; do sleep 2; done
orca terminal close --terminal '<handle>' --tab >/dev/null 2>&1 || true
```

### herdr-app (`HC_TERMINAL_ID` set and `herdr-app status` succeeds)

```bash
rm -f '<file>.done'
SP=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[] | select([.tabs[].terminals[].terminal] | index($t)) | .id')  # this agent's space, not the focused one
out=$(herdr-app do tab.new --space "$SP" --name review-comments --folder "$PWD")
tab=$(echo "$out" | jq -r '.tab')
term=$(echo "$out" | jq -r '.terminal')
hc send "$term" "nvim '<file>'; touch '<file>.done'; exit"
```

Then start a background Bash (`run_in_background: true`) that exits when nvim quits, and closes the tab if it's still there:

```bash
while [ ! -e '<file>.done' ]; do sleep 2; done
herdr-app do tab.close --id "$tab" --confirmed true >/dev/null 2>&1 || true
```

### herdr TUI (`HERDR_ENV=1`)

```bash
out=$(herdr tab create --cwd "$PWD" --label review-comments --focus)
tab=$(echo "$out" | jq -r '.result.tab.tab_id')
pane=$(echo "$out" | jq -r '.result.root_pane.pane_id')
herdr pane run "$pane" "nvim '<file>'; exit"
```

Then start a background Bash (`run_in_background: true`) that exits when the tab closes:

```bash
while herdr tab get "$tab" >/dev/null 2>&1; do sleep 2; done
```

Tell the user in one line that the tab is open and you'll pick up when they quit nvim.

## 4. After the tab closes

Read the file back and show a compact list of the final comments. Then ask whether to post them as inline PR comments (`gh api` review with line comments). Never post without explicit approval.
