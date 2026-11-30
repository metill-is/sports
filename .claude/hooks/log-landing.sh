#!/usr/bin/env bash
# Landing hook: the tooling writes the decision policy's "tell" log row (.claude/rules/decision-policy.md).
# Owner, 2026-11-30: "Yes, mechanise it". The writer lives in the private cockpit repo, tools/log_landing.py
# (its docstring is the design); this shim only finds it and runs it.
#
#   log-landing.sh post            PostToolUse (Bash): `git push` / `gh pr merge` commands go further; prints the
#                                  writer's additionalContext JSON ("Logged <path>; revert: <cmd>")
#   log-landing.sh session-start   SessionStart: the catch-up sweep, detached so session start is not slowed
#
# The writer runs as it is on the cockpit repo's refs/remotes/origin/main, never a working-tree copy, so a branch in
# the shared cockpit checkout cannot change what runs with the owner's credentials. SPORTS_COCKPIT_DIR picks the
# cockpit (default ~/sports/cockpit); only when it is set (an eval sandbox) and its origin/main has no writer does the
# shim fall back to $SPORTS_COCKPIT_DIR/tools/log_landing.py. No writer found: nothing happens. Always exits 0.
set -uo pipefail

mode="${1:-post}"
cockpit="${SPORTS_COCKPIT_DIR:-$HOME/sports/cockpit}"
input=$(cat)

if [ "$mode" = post ]; then
  case "$input" in
    *push*|*merge*) ;;    # cheap prefilter on the raw hook JSON; the writer parses the command properly
    *) exit 0 ;;
  esac
fi

# When the writer is missing or crashes on a real push/merge, say so: the rule reads silence as "logged".
cannot_run() {
  if ! command -v python3 >/dev/null 2>&1; then     # no python: a cruder match, a fixed message
    local re='git.{0,250}push|gh.{0,80}pr.{0,80}merge'
    if [[ $input =~ $re ]]; then
      printf '%s\n' '{"hookSpecificOutput": {"hookEventName": "PostToolUse", "additionalContext": "The landing hook could not run (python3 not found). If this command landed on main, write the log row yourself as .claude/rules/decision-policy.md says. Say this in your reply."}}'
    fi
    return 0
  fi
  printf '%s' "$input" | python3 -I -c '
import json, re, sys
try:
    cmd = str(json.load(sys.stdin).get("tool_input", {}).get("command", ""))
except Exception:
    sys.exit(0)
if re.search(r"\bgit\b[^\n]*\bpush\b|\bgh\b[^\n]*\bpr\b[^\n]*\bmerge\b", cmd):
    msg = ("The landing hook could not run (" + sys.argv[1] + "). If this command landed on main, write the log row "
           "yourself as .claude/rules/decision-policy.md says. Say this in your reply.")
    print(json.dumps({"hookSpecificOutput": {"hookEventName": "PostToolUse", "additionalContext": msg}}))
' "$1" 2>/dev/null
}

dir=$(mktemp -d "${TMPDIR:-/tmp}/log-landing.XXXXXX") || exit 0
tool="$dir/log_landing.py"
cleanup() { rm -f "$tool" "$dir/input.json"; rmdir "$dir" 2>/dev/null; }

if ! git -C "$cockpit" show refs/remotes/origin/main:tools/log_landing.py >"$tool" 2>/dev/null || [ ! -s "$tool" ]; then
  if [ -n "${SPORTS_COCKPIT_DIR:-}" ] && [ -s "$cockpit/tools/log_landing.py" ]; then
    cp "$cockpit/tools/log_landing.py" "$tool"
  else
    cleanup
    [ "$mode" = post ] && cannot_run "writer not found on $cockpit origin/main"
    exit 0
  fi
fi

case "$mode" in
  post)
    if ! printf '%s' "$input" | python3 -I "$tool" hook; then
      cannot_run "the writer failed"
    fi
    cleanup
    ;;
  session-start)
    printf '%s' "$input" >"$dir/input.json"
    nohup bash -c 'python3 -I "$1/log_landing.py" session-start <"$1/input.json" >/dev/null 2>&1;
                   rm -f "$1/log_landing.py" "$1/input.json"; rmdir "$1"' _ "$dir" >/dev/null 2>&1 </dev/null &
    ;;
  *)
    cleanup
    ;;
esac
exit 0
