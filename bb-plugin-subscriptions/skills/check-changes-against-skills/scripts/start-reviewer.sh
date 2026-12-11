#!/usr/bin/env bash
# Starts a sub-thread of this thread, in the same folder, that checks what this thread changes against skills.
# Usage: start-reviewer.sh <skill>...
set -euo pipefail

if (($# == 0)); then
  echo "Usage: start-reviewer.sh <skill>..." >&2
  exit 1
fi
skills=$(printf '%s, ' "$@")
skills=${skills%, }

spawned=$(
  bb thread spawn --parent-self --project "$BB_PROJECT_ID" --environment "$BB_ENVIRONMENT_ID" \
    --title "Skills reviewer" --parent-notifications stuck --json --prompt-file - <<PROMPT
You check what @thread:$BB_THREAD_ID changes against these skills: $skills.

You will get a message each time it finishes a turn that changed files or commits, which says what to do. For now, load the skills and end your turn.
PROMPT
) || {
  echo "$spawned" >&2
  exit 1
}
reviewer=$(jq -r .id <<<"$spawned")

prompt=$(
  cat <<PROMPT
Check what that thread changed, and any commits it made, against these skills: $skills. Load the ones you don't have in front of you. This isn't a general code review: look only for what goes against one of the skills.

If you find something, send it to the thread with \`bb thread tell $BB_THREAD_ID\`. For each thing, say where it is, which skill it goes against and what to do about it. Leave out what you have already told it. If you find nothing, don't tell it so; just end your turn.

Don't change any files yourself, since that thread is working in the same folder.
PROMPT
)
# What this prints is addressed to the subscribed thread, the reviewer.
bb subscriptions add bb.thread.turn.ended "$BB_THREAD_ID" \
  --filters '{"bb.thread.turn.ended": {"any": [{"exists": ["files"]}, {"exists": ["commits"]}]}}' \
  --thread "$reviewer" --prompt "$prompt" >/dev/null
echo "The reviewer is @thread:$reviewer."
