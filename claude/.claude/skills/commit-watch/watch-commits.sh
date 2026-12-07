#!/usr/bin/env bash
# Emits "commit <sha>" for each new commit by the user on the current branch.
# Usage: watch-commits.sh [start-sha]
branch=$(git branch --show-current)
last=${1:-$(git rev-parse HEAD)}
me=$(git config user.email)
echo "watching $branch from $(git rev-parse --short "$last")"
while true; do
  sleep 2
  [ "$(git branch --show-current 2>/dev/null)" = "$branch" ] || continue
  cur=$(git rev-parse HEAD 2>/dev/null) || continue
  [ "$cur" = "$last" ] && continue
  if git merge-base --is-ancestor "$last" "$cur" 2>/dev/null; then
    git rev-list --reverse --no-merges --author="$me" "$last..$cur" | sed 's/^/commit /'
  elif [ "$(git log -1 --format=%ae "$cur")" = "$me" ]; then
    echo "commit $cur (rewritten history, e.g. amend/rebase)"
  fi
  last=$cur
done
