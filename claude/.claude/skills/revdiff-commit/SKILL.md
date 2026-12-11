---
name: revdiff-commit
description: Open the uncommitted changes in revdiff; when the user closes it, address any annotations and reopen, and once a review closes with no annotations, commit. Use when the user types /revdiff-commit or asks to review changes in revdiff and commit if there's nothing to fix.
argument-hint: 'optional: commit message'
---

# Review uncommitted changes in revdiff, then commit

Running this skill is the user's approval to commit once a review closes with no annotations. Never push.

## 1. Describe the review

- Needs uncommitted changes (`git status --porcelain`); if there are none, say so and stop. If on the default branch, ask before going further.
- Write `<scratchpad>/revdiff-commit/desc.md`: a `#` title, what changed and what to look at, and check results. On a re-review, add how each annotation was addressed and answer any questions.

## 2. Open revdiff

Review the working tree: no ref, `--untracked`, `--description-file=<d>/desc.md`.

### herdr-app (`HC_TERMINAL_ID` set and `herdr-app status` succeeds)

The plugin launcher doesn't support herdr-app, so open a tab directly:

```bash
d=<scratchpad>/revdiff-commit; rm -f "$d/out.md" "$d/done"
argv=$(jq -cn --arg d "$d" '["sh","-c","revdiff --untracked --description-file=\"$1/desc.md\" -o \"$1/out.md\"; touch \"$1/done\"","sh",$d]')
SP=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[] | select([.tabs[].terminals[].terminal] | index($t)) | .id')  # this agent's space, not the focused one
herdr-app do tab.new --space "$SP" --name review --folder "$PWD" --argv "$argv"
```

Note the `tab` id from the output, then wait in a background Bash (`run_in_background: true`):

```bash
while [ ! -e '<d>/done' ]; do sleep 2; done
herdr-app do tab.close --id '<tab>' --confirmed true >/dev/null 2>&1 || true
cat '<d>/out.md' 2>/dev/null || true
```

Tell the user in one line that revdiff is open, then end your turn. Non-empty output means annotations; revdiff writes no `out.md` on a clean close.

### Elsewhere

Use the `revdiff:revdiff` skill's launcher exactly as its Step 2 describes (resolve `launch-revdiff.sh`, then run it with `--untracked --description-file=<d>/desc.md` and the maximum Bash timeout). Exit `10` with output means annotations; exit `0` with no output means a clean close. On a timeout, follow that skill's Step 3 fallback.

## 3. When revdiff closes

- **Annotations:** address every one directly (no plan mode). Code directives: change the code. Questions (`??`, or starting with explain/why/what/how/clarify): answer in `desc.md`, changing code only if the answer shows it's needed. Run fast relevant checks if the project supports them, then go back to step 1. Never commit until a review closes with no annotations.
- **No annotations:** `git add -A`, then commit following the CLAUDE.md commit rule (herdr-app: `herdr-commit "<msg>"`; Emacs agent-shell: magit; elsewhere: `git commit -v -e -m "<msg>"` in nvim in a new tab). Use the args as the message if given; otherwise write a concise one in the repo's style (e.g. the ticket key from the branch name), with no Claude attribution. Tell the user in one line that the commit message is open.

If the user says stop, stop and leave the changes uncommitted.
