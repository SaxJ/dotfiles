---
name: review-revdiff
description: Run /code-review, then open the findings as inline annotations on the diff in revdiff so the user can edit, drop or add comments before they're used. Use when the user types /review-revdiff or asks to run a code review and open/annotate it in revdiff.
---

# Review, then annotate in revdiff

Args are passed straight to `code-review` (e.g. `high`, `high 9657`).

## 1. Run the review

Invoke the `code-review` skill via the Skill tool with the user's args. Do not pass `--comment` or `--fix`. Wait for its result. Never invent findings. If there are none, say so and stop.

## 2. Write the annotations file

Write `<scratchpad>/review-annotations.md` in revdiff's `-o` format, one block per finding, most severe first:

```markdown
## path/to/file.ts:42 (+)
[BLOCK] One-line comment as it would be posted.
Failure: concrete scenario.

## path/to/other.ts (file-level)
[Nit] ...
```

- Paths relative to the repo root; `(+)` for added/context lines, `(-)` for removed lines, `(file-level)` when no line fits. Use `:start-end` for ranges.
- Use the AGENTS.md tone markers (`[BLOCK]`, `[WDYT]`, `[Nit]`, …). Keep each comment terse.

## 3. Open revdiff

Follow the `revdiff:revdiff` skill's launcher flow (resolve launcher, then run it in a separate plain call, max timeout, not backgrounded) with:

- the ref matching what was reviewed: branch vs `master`/main for a branch review, no ref for uncommitted changes; for a PR not checked out, use `--stdin-file` with `gh pr diff` output instead (note `--stdin` can't take `--annotations`, so fall back to the `review-edit` skill in that case)
- `--annotations=<scratchpad>/review-annotations.md`
- `--description="Code review findings — edit, delete or add annotations, then quit."`

**herdr-app** (`HC_TERMINAL_ID` set and `herdr-app status` succeeds): the launcher doesn't support it, so run revdiff directly in a new tab instead:

```bash
S=<scratchpad>; rm -f $S/review-out.md $S/review-out.done
SP=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[] | select([.tabs[].terminals[].terminal] | index($t)) | .id')  # this agent's space, not the focused one
out=$(herdr-app do tab.new --space "$SP" --name review --folder "$PWD")
tab=$(echo "$out" | jq -r '.tab'); term=$(echo "$out" | jq -r '.terminal')
hc send "$term" "revdiff <ref> --annotations=$S/review-annotations.md -o $S/review-out.md --description='...'; touch $S/review-out.done; exit"
```

Then a background Bash (`run_in_background: true`) that waits for `review-out.done`, closes the tab (`herdr-app do tab.close --id "$tab" --confirmed true`) and cats `review-out.md`.

Tell the user in one line that revdiff is open.

## 4. After revdiff exits

The captured annotations are the final review comments, **not** code-change directives — do not enter the revdiff skill's plan/fix loop. Answer any `??`/explain annotations inline in chat.

Show a compact list of the final comments, then ask whether to:
- post them as inline PR comments (`gh api` review with line comments), or
- fix them in the working tree.

Never post or change code without explicit approval. If the user quit with no annotations, report that and stop.
