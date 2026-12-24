#!/usr/bin/env bash
# pull-main.sh - Keep the repository's main worktree up to date with origin/main.

set -euo pipefail

usage() {
  printf 'Usage: %s [--interval SECONDS]\n' "${0##*/}"
  printf 'Pull origin/main immediately and then every SECONDS (default: 5).\n'
  printf 'Run from any worktree of the repository. Stop with Ctrl-C.\n'
}

interval=5
case "${1:-}" in
  '') ;;
  -h|--help)
    usage
    exit 0
    ;;
  --interval)
    if [[ $# != 2 || ! "$2" =~ ^[1-9][0-9]*$ ]]; then
      usage >&2
      exit 2
    fi
    interval=$2
    ;;
  *)
    usage >&2
    exit 2
    ;;
esac

main_worktree=''
worktree=''
while IFS= read -r -d '' field; do
  case "$field" in
    'worktree '*) worktree=${field#worktree } ;;
    'branch refs/heads/main')
      main_worktree=$worktree
      break
      ;;
  esac
done < <(git worktree list --porcelain -z)

if [[ -z "$main_worktree" ]]; then
  printf 'No main worktree found. Check out main before running this script.\n' >&2
  exit 1
fi

printf 'Updating main in %s every %s seconds. Press Ctrl-C to stop.\n' \
  "$main_worktree" "$interval"

while [[ "$(git -C "$main_worktree" symbolic-ref --quiet HEAD)" == refs/heads/main ]]; do
  if ! git -C "$main_worktree" pull --ff-only origin main; then
    printf 'Pull failed. Retrying in %s seconds.\n' "$interval" >&2
  fi
  sleep "$interval"
done

printf 'The main worktree changed branches. Stopping.\n' >&2
exit 1
