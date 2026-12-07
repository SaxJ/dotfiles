alias vim=nvim
alias lg=lazygit
alias v=nvim
# alias hx=helix

alias ytd="yt-dlp -x --audio-format best --audio-quality 0 --embed-metadata --embed-thumbnail -o \"~/Music/%(title)s.%(ext)s\" --restrict-filenames"

alias ls="ls --color"

alias gp="git push"
alias ga="git add -i"
alias gs="git status"
alias gd="git diff"
alias gc="git commit"
alias gci="git commit --interactive"
alias gl="git log --graph"
alias gmt="git mergetool"
alias gmm="git merge master"
alias gf="git fuzzy"

alias ci="timelog clockin"
alias co="timelog clockout"

alias vpnc="openvpn3 session-start --config ~/office.ovpn"
alias vpnd="openvpn3 session-manage --disconnect --config ~/office.ovpn"

title() {
  echo -ne "\033]0;$1\007"
}

function cd() {
  [[ $- == *i* ]] || { builtin cd "$@"; return; }
  z "$1"
  if [[ -n "$ZELLIJ_SESSION_NAME" ]]; then
    zellij action rename-tab "$(basename "$(pwd)")"
  fi
}

# Kakoune
function k() {
  kak -C $ZELLIJ_SESSION_NAME
}

function prc() {
	title="$(git branch --show-current): "
	gh pr create -d -t "$title" -e
}

function serve() {
  npx http-server "$1" -o -p 8080
}

git_relative_path() {
  local file_path="$1"
  local git_root
  git_root=$(git -C "$(dirname "$file_path")" rev-parse --show-toplevel 2>/dev/null) || {
    echo "Error: Not inside a git repository" >&2
    return 1
  }

  realpath --relative-to="$git_root" "$(realpath "$file_path")"
}

function ru() {
  local root=$(git rev-parse --show-toplevel)
  local project=$(basename "$root")
  local file=$(git_relative_path "$1")

  scp "$root/$file" "minikube:/home/ubuntu/$project/$file"
}

function rd() {
  local root=$(git rev-parse --show-toplevel)
  local project=$(basename "$root")
  local file=$(git_relative_path "$1")

  scp "minikube:/home/ubuntu/$project/$file" "$root/$file"
}

function jt() {
  local ticket=$(board_tickets)
  git co -b "$ticket"
}

_wti_row() {
  local repo=$1 path=$2 branch=$3 st=-
  if [ "$path" = "$repo" ]; then st=MAIN
  elif [ "$branch" != "(detached)" ]; then
    st=$(cd "$repo" && gh pr list --state all --head "$branch" --json state -q '.[0].state' 2>/dev/null)
  fi
  local c
  case "${st:=-}" in OPEN) c=32 ;; MERGED) c=35 ;; CLOSED) c=31 ;; *) c=90 ;; esac
  printf "%-16s %-50s \033[%dm%-6s\033[0m\t%s\n" "$(basename "$repo")" "$branch" "$c" "$st" "$path"
}

# Worktree rows: "repo branch state<TAB>path" for the current repo, or every multi-worktree repo in $1
_wti_rows() {
  local dir=$1 repos wts tmp i=0
  if [ -n "$dir" ]; then
    repos=$(find "$dir" -mindepth 2 -maxdepth 2 -name .git -type d -printf '%h\n' | sort)
  else
    repos=$(dirname "$(realpath "$(git rev-parse --git-common-dir)")") || return
  fi
  wts=$(while read -r repo; do
    git -C "$repo" worktree list --porcelain | awk -v repo="$repo" -v all="${dir:+1}" '
      /^worktree /{p=substr($0,10)}
      /^branch /{sub("refs/heads/","",$2); rows[n++]=repo"\t"p"\t"$2}
      /^detached/{rows[n++]=repo"\t"p"\t(detached)"}
      END{if (!all || n>1) for (i=0;i<n;i++) print rows[i]}'
  done <<<"$repos")
  [ -n "$wts" ] || return 0
  tmp=$(mktemp -d)
  while IFS=$'\t' read -r repo path branch; do
    _wti_row "$repo" "$path" "$branch" >"$tmp/$i" &
    i=$((i + 1))
  done <<<"$wts"
  wait
  cat $(ls -v "$tmp"/*)
  rm -rf "$tmp"
}

_wti_remove() {
  local path=$1 repo
  repo=$(dirname "$(realpath "$(git -C "$path" rev-parse --git-common-dir)")")
  wt -C "$repo" remove --foreground "$path" ||
    { read -rp "Force delete $path? [y/N] " ans && [[ "$ans" =~ ^[Yy]$ ]] &&
      wt -C "$repo" remove --foreground --force "$path"; }
}

# Interactive worktree switcher with PR status: wti [dir of repos]
wti() {
  local dir=${1:+$(realpath "$1")} rows out key selected path merged
  while true; do
    rows=$(_wti_rows "$dir") || return
    [ -n "$rows" ] || { echo "No worktrees" >&2; return 1; }
    out=$(fzf --ansi --height 60% --reverse --delimiter='\t' --with-nth=1 \
      --header 'enter: cd | ctrl-o: open | ctrl-d: delete | ctrl-x: delete all merged' \
      --expect=ctrl-o,ctrl-d,ctrl-x <<<"$rows") || return
    key=$(head -1 <<<"$out")
    selected=$(sed -n 2p <<<"$out")
    path=$(cut -f2 <<<"$selected")

    case "$key" in
    ctrl-o)
      [ "$HERDR_ENV" = 1 ] && herdr workspace create --cwd "$path" --label "$(basename "$path")" --focus
      return
      ;;
    ctrl-d)
      [[ "$selected" == *MAIN* ]] && { echo "Refusing to delete main worktree" >&2; continue; }
      read -rp "Delete worktree $path? [y/N] " ans
      [[ "$ans" =~ ^[Yy]$ ]] && _wti_remove "$path"
      ;;
    ctrl-x)
      merged=$(grep -P 'MERGED\033' <<<"$rows" | cut -f2)
      [ -n "$merged" ] || { echo "No merged worktrees" >&2; continue; }
      printf '%s\n' "$merged"
      read -rp "Delete these $(wc -l <<<"$merged") worktrees? [y/N] " ans
      [[ "$ans" =~ ^[Yy]$ ]] && while read -r p; do _wti_remove "$p" </dev/tty; done <<<"$merged"
      ;;
    *)
      cd "$path" || return
      return
      ;;
    esac
  done
}
