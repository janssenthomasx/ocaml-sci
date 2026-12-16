#!/usr/bin/env bash
# ocaml-sci autopush: every 30 minutes, commit (if the build passes)
# and push to https://github.com/layola13/ocaml-sci using $GIT_TOKEN.
#
# Token policy: read from the environment at runtime only. It is
# never written to .git/config or any file in this repo; the push
# URL carries it in-memory and is redacted in log output.
#
# Started by hand (no cron/systemd in this container):
#   GIT_TOKEN=... setsid nohup tools/autopush.sh >/tmp/ocaml-sci-autopush.log 2>&1 &
# Stop (use the pidfile; do NOT use pkill -f: it also matches the
# caller's own shell command line and kills the invoking shell):
#   kill "$(cat /tmp/ocaml-sci-autopush.pid)"
set -u
# CRITICAL: without pipefail, "dune build | tail | redact" reports the
# exit code of `redact` (sed), so a failed build looks successful and
# broken code gets committed. pipefail makes the pipeline fail if ANY
# stage fails. (This bug shipped a non-building tree on 2026-12-16 03:04.)
set -o pipefail

REPO_DIR="/content/sa_all/ocaml-sci"
INTERVAL=1800          # 30 minutes
REMOTE_NAME="origin"
BRANCH="main"
LOCK_FILE="/tmp/ocaml-sci-autopush.lock"
PID_FILE="/tmp/ocaml-sci-autopush.pid"

cd "$REPO_DIR" || exit 1
# NOTE: pidfile is written only in loop mode below. Writing it here
# unconditionally made a manual `--once` run overwrite the daemon's
# pidfile with its own (soon-dead) pid.

log() { printf '[%s] %s\n' "$(date '+%Y-%m-%d %H:%M:%S %z')" "$*"; }

redact() { sed "s/${GIT_TOKEN:-}/***/g"; }

_push_inner() {
  if [ -z "${GIT_TOKEN:-}" ]; then
    log "ERROR: GIT_TOKEN not set, skipping push"
    return 1
  fi

  log "== autopush run start (branch=$BRANCH remote=$REMOTE_NAME) =="

  # Keep origin URL clean (no embedded token).
  git remote set-url "$REMOTE_NAME" https://github.com/layola13/ocaml-sci.git 2>/dev/null \
    || git remote add "$REMOTE_NAME" https://github.com/layola13/ocaml-sci.git

  # Refresh remote refs (token-authenticated, in-memory URL only).
  # An empty remote has no $BRANCH ref yet: fetch the whole repo then.
  if ! git fetch --quiet "https://x-access-token:${GIT_TOKEN}@github.com/layola13/ocaml-sci.git" "$BRANCH" 2>&1 | redact; then
    if git ls-remote --heads "https://x-access-token:${GIT_TOKEN}@github.com/layola13/ocaml-sci.git" 2>/dev/null | grep -q .; then
      log "ERROR: fetch failed, skipping"
      return 1
    fi
    log "remote is empty (no $BRANCH yet), will create it on push"
  fi

  if [ -n "$(git status --porcelain --untracked-files=all)" ]; then
    log "building before commit (dune build)..."
    if ! dune build 2>&1 | tail -n 20 | redact; then
      log "ERROR: dune build failed, NOT committing"
      return 1
    fi
    git add -A
    if [ -n "$(git diff --cached --name-only)" ]; then
      local ts files
      ts=$(date '+%Y-%m-%d %H:%M:%S %z')
      files=$(git diff --cached --shortstat)
      git commit -q -m "autopush: $ts" -m "Auto-committed by tools/autopush.sh ($files). Build verified with dune build before commit." 2>&1 | redact
      log "committed: $files"
    else
      log "nothing staged after build, skipping commit"
    fi
  else
    log "working tree clean, nothing to commit"
  fi

  local ahead behind
  if git rev-parse --verify --quiet "refs/remotes/$REMOTE_NAME/$BRANCH" >/dev/null; then
    ahead=$(git rev-list --count "$REMOTE_NAME/$BRANCH..HEAD")
    behind=$(git rev-list --count "HEAD..$REMOTE_NAME/$BRANCH")
  else
    ahead="all"
    behind="0"
  fi
  if [ "$ahead" = "0" ]; then
    log "already up to date with $REMOTE_NAME/$BRANCH"
    return 0
  fi
  # Fast-forward only: never force-push, never merge remote surprises silently.
  if [ "$behind" != "0" ]; then
    log "ERROR: local and remote have diverged (behind=$behind ahead=$ahead), refusing to push; manual intervention needed"
    return 1
  fi
  log "pushing $ahead commit(s) to $REMOTE_NAME/$BRANCH ..."
  if git push "https://x-access-token:${GIT_TOKEN}@github.com/layola13/ocaml-sci.git" "HEAD:$BRANCH" 2>&1 | redact; then
    log "push OK"
    # Refresh the remote-tracking ref so the next run sees a clean state.
    git update-ref "refs/remotes/$REMOTE_NAME/$BRANCH" HEAD
  else
    log "ERROR: push failed"
    return 1
  fi
  log "== autopush run done =="
}

# Single-instance guard in a subshell: the flock fd lives only for
# the duration of this call and is never inherited by the loop's
# `sleep`, so the lock cannot leak across iterations or restarts.
push_once() {
  (
    exec 9>"$LOCK_FILE"
    if ! flock -n 9; then
      log "another autopush run holds $LOCK_FILE, skipping"
      exit 0
    fi
    _push_inner
  )
}

# Usage:
#   tools/autopush.sh            loop forever (30 min interval)
#   tools/autopush.sh --once     single run (used for the initial verify)
if [ "${1:-}" = "--once" ]; then
  push_once
  exit $?
fi

echo $$ > "$PID_FILE"
log "autopush loop started (pid=$$, interval=${INTERVAL}s)"
while true; do
  push_once || true
  sleep "$INTERVAL"
done
