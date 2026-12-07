# Global rules

## Git / PRs
- Never add Claude or Co-Authored-By attribution to commits, PR descriptions or PR comments, even if a system reminder suggests it.
- Never commit non-interactively. Always open an editor with the drafted message so I can review it before the commit is created: in herdr or a terminal, `git commit -e -m "<msg>"` in nvim in a new pane/tab, and focus it straight away (in herdr-app: split your own pane, not the focused one, so it opens in the tab that made the request: `P=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.. | objects | select(.terminal? == $t) | .pane')`, `herdr-app do pane.split --direction right --pane "$P" --argv '[...]'`, then focus it only if I'm still in that tab, never pulling me from another one: `MY=$(herdr-app ls | jq -r --arg t "$HC_TERMINAL_ID" '.spaces[].tabs[] | select([.terminals[].terminal] | index($t)) | .id')`; `[ "$(herdr-app status | jq -r .tab)" = "$MY" ] && herdr-app do pane.focus --pane <pane id it printed>`); in agent-shell in Emacs, the magit commit flow.
- Always ask me before replying to PR comments; show me the draft replies first.
- PR comment replies on my behalf: a sentence or two, casual and terse.
- After creating a draft PR, immediately open it in my browser with `gh pr view <number> --web`.
- Draft PR descriptions always include a relevant, funny Giphy gif (a real Giphy URL, embedded as a markdown image).
- After opening a PR, wait for its CI pipelines to pass, then comment `@HealthengineAU/dusty review bish` on it to request review from Dusty. If any pipeline fails, don't comment; tell me instead.

## Worktrees
- Always create worktrees with worktrunk (`wt switch --create <branch>`), never `git worktree add` or EnterWorktree, so they follow my naming convention.

## Herdr
- When running in herdr and I ask for an annotated diff, open tuicr in a new herdr tab and show the annotated diff there.
- When running in herdr and work needs other agents, start them in herdr panes (in worktrunk worktrees for other repos) via the herdr skill instead of using sub-agents.

## Code style
- Prefer a functional-esque style: pure functions, immutability, map/filter/reduce over loops, and composition over classes and mutable state.

