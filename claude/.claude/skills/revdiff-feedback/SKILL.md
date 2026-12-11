---
name: revdiff-feedback
description: Open revdiff in a new herdr-app tab so the user can review the current changes (working tree if dirty, otherwise the branch vs its base) and annotate them, then address the annotations as feedback. Use when the user types /revdiff-feedback or asks to review the changes in revdiff/herdr and give feedback.
---

# Review changes in revdiff, then address the feedback

## 1. Pick what to diff

- **Working tree dirty** (`git status --porcelain` non-empty): `revdiff --untracked`.
- **Clean:** diff the branch against its base:
  ```bash
  def=$(git symbolic-ref --short refs/remotes/origin/HEAD 2>/dev/null || echo origin/master)
  base=$(git merge-base HEAD "$def")
  ```
  then `revdiff "$base"`. If `base` equals `HEAD`, there's nothing to review: say so and stop.

Write a short `desc.md` (what's being reviewed: "Uncommitted changes" or "`<branch>` vs `<default>`", plus a one-line summary of the changes if you made them in this session).

## 2. Open it in a herdr-app tab

Requires `HC_TERMINAL_ID` set and `herdr-app status` succeeding. If not, fall back to the `revdiff:revdiff` skill's launcher with the same args, and stop following this section.

```bash
d=$(mktemp -d -t revdiff-feedback.XXXXXX)  # write desc.md here
argv=$(jq -cn --arg d "$d" --arg args "<revdiff args from step 1>" \
  '["sh","-c","revdiff \($args) --description-file=\"$1/desc.md\" -o \"$1/out.md\"; touch \"$1/done\"","sh",$d]')
SP=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[] | select([.tabs[].terminals[].terminal] | index($t)) | .id')  # this agent's space, not the focused one
herdr-app do tab.new --space "$SP" --name review --folder "$PWD" --argv "$argv"
```

Note the `tab` id from the output, then wait in a background Bash (`run_in_background: true`):

```bash
while [ ! -e '<d>/done' ]; do sleep 2; done
herdr-app do tab.close --id '<tab>' --confirmed true >/dev/null 2>&1 || true
cat '<d>/out.md' 2>/dev/null
```

Tell the user in one line that revdiff is open, then end your turn.

## 3. Address the feedback

- **Empty output:** the user quit with no annotations. Say so and stop.
- **Annotations:** each `## path:line` block is feedback on that spot.
  - Code directives: make the change.
  - Questions (`??`, or starting with explain/why/what/how/clarify): answer in chat; change code only if the answer shows it's needed.
- Run fast, relevant checks (typecheck, touched tests) after changes.
- Reply with one line per annotation saying how it was handled, then offer another revdiff pass.

Never commit, push or post anything as part of this skill.
