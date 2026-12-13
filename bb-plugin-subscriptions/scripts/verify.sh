#!/usr/bin/env bash
# Checks the live subscriptions plugin: that it is running, that what it last told each thread still matches GitHub
# and GitLab, and that threads got their messages exactly once. Covers PRs and MRs, branches, tags, Maven Central
# artifacts, local branches and other bb threads.
#
# Usage: verify.sh [days]   (default 7: how far back to check delivered messages)
# Needs bb, gh, glab, jq and sqlite3, and network access, so run it outside any sandbox.
# Exits 1 if it found a problem. A stored state that differs from the live one is reported but is only a problem
# if it is still there on a rerun two minutes later: the plugin checks every minute.

set -uo pipefail
DB=${SUBSCRIPTIONS_DB:-$HOME/.bb/plugins/subscriptions/data.db}
DAYS=${1:-7}
problems=0
problem() { echo "  PROBLEM: $*"; problems=$((problems + 1)); }

echo "== Plugin"
status=$(bb plugin list 2>&1 | awk '/^subscriptions@/ {p = 1; print; next} p && /^[^ ]/ {p = 0} p')
echo "$status"
grep -q ' running' <<<"$status" || problem "the plugin is not running"
# "last: running" means a poll is in progress right now, which is normal.
grep -q -E 'last: (ok|running)' <<<"$status" || problem "the poll schedule's last run did not succeed"

echo
echo "== Plugin log: errors and warnings"
log=$(bb plugin logs subscriptions 2>&1)
# A failed check is retried once and logged; the retry usually succeeds, so those lines are counted, not flagged.
retries=$(grep -c 'retrying once' <<<"$log")
echo "  checks retried after a failure: $retries"
flagged=$(grep -i -E 'error|warn' <<<"$log" | grep -v 'retrying once')
if [[ -n $flagged ]]; then
  echo "$flagged" | tail -20
  problem "the plugin logged $(wc -l <<<"$flagged") error or warning lines (last 20 above)"
else
  echo "  none"
fi

# Live state, worked out independently of the plugin's code, in the plugin's stored form (see WatchState.encode).
github_change() {
  gh pr view "$1" --json state,headRefOid,statusCheckRollup --jq '
    def latest: group_by(if .__typename == "StatusContext" then .context else "\(.workflowName)/\(.name)" end)
      | map(max_by(.startedAt // ""));
    def result:
      if .__typename == "StatusContext" then
        {SUCCESS: "Passed", FAILURE: "Failed", ERROR: "Failed", PENDING: "Pending", EXPECTED: "Pending"}[.state] // "Unknown:\(.state)"
      elif .status != "COMPLETED" then "Pending"
      else {SUCCESS: "Passed", NEUTRAL: "Passed", SKIPPED: "Passed", FAILURE: "Failed", TIMED_OUT: "Failed",
            ACTION_REQUIRED: "Failed", STARTUP_FAILURE: "Failed", STALE: "Failed", CANCELLED: "Canceled"}[.conclusion]
           // "Unknown:\(.conclusion)"
      end;
    ([.statusCheckRollup // [] | latest[] | result]) as $r
    | (if ($r | length) == 0 then "NoCi"
       elif ($r | index("Failed")) then "Failed"
       elif ($r | index("Canceled")) then "Canceled"
       elif ($r | index("Pending")) then "Pending"
       elif ($r | all(. == "Passed")) then "Passed"
       else "Unknown:\($r | unique | join(","))" end) as $ci
    | "change \({OPEN: "Open", MERGED: "Merged", CLOSED: "Closed"}[.state] // "Unknown:\(.state)") \($ci) \(.headRefOid)"'
}

gitlab_change() { # host project-uri number
  glab api --hostname "$1" "projects/$2/merge_requests/$3" | jq -r '
    .head_pipeline as $p
    | (if $p == null then "NoCi"
       elif $p.sha != .sha and ($p.ref | test("^refs/merge-requests/.*/(merge|train)$") | not) then "Pending"
       else {success: "Passed", failed: "Failed", canceled: "Canceled", canceling: "Canceled", skipped: "NoCi",
             created: "Pending", waiting_for_resource: "Pending", preparing: "Pending", pending: "Pending",
             running: "Pending", scheduled: "Pending", manual: "Pending", waiting_for_callback: "Pending"}[$p.status]
            // "Unknown:\($p.status)"
       end) as $ci
    | "change \({opened: "Open", locked: "Open", merged: "Merged", closed: "Closed"}[.state] // "Unknown:\(.state)") \($ci) \(.sha)"'
}

uri() { jq -rn --arg p "$1" '$p | @uri'; }

# Forge subjects are stored as URLs: a pull or merge request's, a branch's (…/tree/<branch>), or a repository's.
forge_live() { # kind url
  local kind=$1 url=$2 host path
  host=$(sed -E 's#^https?://([^/]+).*#\1#' <<<"$url")
  path=$(sed -E 's#^https?://[^/]+/##; s#/$##' <<<"$url")
  case $kind in
    gitlab.merge_request) gitlab_change "$host" "$(uri "${path%%/-/*}")" "${path##*/}" ;;
    github.pull_request)
      local out ci sha
      out=$(github_change "$url")
      read -r _ _ ci sha <<<"$out"
      # Workflow runs held for approval or still running don't appear among the checks.
      if [[ $ci == Passed || $ci == NoCi ]]; then
        local repo=${path%%/pull/*} runs
        runs=$(gh api --hostname "$host" "repos/$repo/actions/runs?head_sha=$sha&per_page=100" \
          --jq '[.workflow_runs[] | if .conclusion == "action_required" then "held" elif .status != "completed" then "running" else "done" end] | unique | join(",")')
        if [[ $runs == *held* ]]; then out=${out/ $ci / AwaitingApproval }
        elif [[ $runs == *running* ]]; then out=${out/ $ci / Pending }; fi
      fi
      echo "$out" ;;
    gitlab.branch)
      glab api --hostname "$host" "projects/$(uri "${path%%/-/*}")/repository/branches/$(uri "${path#*/-/tree/}")" |
        jq -r '"branch \(.commit.id)"' ;;
    gitlab.repository)
      glab api --hostname "$host" "projects/$(uri "$path")/repository/tags?order_by=updated&per_page=100" |
        jq -r '"tags " + (map(.name) | join(" ")) | rtrimstr(" ")' ;;
    github.branch)
      local repo=${path%%/tree/*}
      gh api --hostname "$host" "repos/$repo/branches/${path#*/tree/}" --jq '"branch \(.commit.sha)"' ;;
    github.repository)
      gh api --hostname "$host" graphql -F o="${path%%/*}" -F r="${path#*/}" -f query='query($o: String!, $r: String!) {
        repository(owner: $o, name: $r) { refs(refPrefix: "refs/tags/", first: 100,
          orderBy: {field: TAG_COMMIT_DATE, direction: DESC}) { nodes { name } } } }' \
        --jq '"tags " + ([.data.repository.refs.nodes[].name] | join(" ")) | rtrimstr(" ")' ;;
    *) echo "Unknown:kind" ;;
  esac
}

# Thread subjects are stored as the thread's id. When the thread's turns are watched, the stored state also has where
# in the thread's log the last turn reported ended.
thread_live() { # id stored-state
  local life
  life=$(bb thread show "$1" --json 2>/dev/null | jq -r '
    (.thread // .) as $t
    | if $t.deletedAt != null then "thread Deleted" elif $t.archivedAt != null then "thread Archived"
      elif $t.id != null then "thread Open" else "Unknown:thread" end') || life="Unknown:thread"
  if [[ $2 == *" turn-end "* ]]; then
    echo "$life turn-end $(bb thread log "$1" --all --json 2>/dev/null |
      jq -r '[.[] | select(.type == "turn/completed").seq] | max // 0')"
  else
    echo "$life"
  fi
}

# Local branches are stored as /path/to/repo#branch.
local_live() {
  local sha
  sha=$(git -C "${1%%#*}" rev-parse --verify --quiet "refs/heads/${1#*#}^{commit}") && echo "local-branch $sha" ||
    echo "Unknown:branch"
}

# Maven Central subjects are stored as group:artifact, or group:artifact:version.
maven_live() {
  local g a v base
  IFS=: read -r g a v <<<"$1"
  base="https://repo1.maven.org/maven2/${g//.//}/$a"
  if [[ -n $v ]]; then
    case $(curl -s -o /dev/null -w '%{http_code}' -I "$base/$v/$a-$v.pom?bb=$(date +%s)") in
      200) echo "maven-version available" ;; 404) echo "maven-version pending" ;; *) echo "Unknown:http" ;;
    esac
  else
    local versions
    versions=$(curl -s "$base/maven-metadata.xml?bb=$(date +%s)" | grep -o '<version>[^<]*</version>' | sed 's/<[^>]*>//g' | tr '\n' ' ' | sed 's/ $//')
    echo "maven-versions${versions:+ $versions}"
  fi
}

echo
echo "== Active subscriptions: stored state against live state"
active=$(sqlite3 -separator $'\t' "$DB" "SELECT id, thread_id, kind, subject, state, ifnull(check_error, '') FROM subscriptions WHERE ended_at IS NULL ORDER BY id")
[[ -z $active ]] && echo "  none"
while IFS=$'\t' read -r id thread kind subject stored check_error; do
  [[ -z ${id:-} ]] && continue
  case $kind in
    maven_central.*) live=$(maven_live "$subject" 2>&1) ;;
    bb.thread) live=$(thread_live "$subject" "$stored" 2>&1) ;;
    git.branch) live=$(local_live "$subject" 2>&1) ;;
    *) live=$(forge_live "$kind" "$subject" 2>&1) ;;
  esac
  if [[ $stored == change\ * ]]; then
    # The stored form also holds the updated time and the reviews and comments already reported; compare the rest.
    read -r k l c sha updated seen <<<"$stored"
    stored="$k $l $c $sha"
    seen_count=$([[ $seen == seen:* ]] && tr ',' '\n' <<<"${seen#seen:}" | grep -c . || echo "not yet read")
  fi
  echo "  #$id $kind $subject (thread $thread)"
  [[ $stored == change\ * ]] && echo "    reviews and comments already reported: $seen_count"
  echo "    stored: ${stored:0:160}"
  echo "    live:   ${live:0:160}"
  [[ -n $check_error ]] && problem "#$id is currently failing to check: $check_error"
  [[ $live == *Unknown:* ]] && problem "#$id has a state this script doesn't recognize"
  if [[ $live != "$stored" ]]; then
    read -r s_kind s_life _ <<<"$stored"
    read -r l_kind l_life l_ci _ <<<"$live"
    if [[ $s_kind == change && $l_life == "$s_life" && $l_ci == Pending ]]; then
      # Pending CI is never reported, so the stored result stays until the new commit's CI finishes.
      echo "    differs only because CI is running on a newer commit; nothing to deliver yet"
    elif [[ $s_kind == tags ]] && [[ -z $(comm -13 <(tr ' ' '\n' <<<"${stored#tags}" | sort) <(tr ' ' '\n' <<<"${live#tags}" | sort) | grep .) ]]; then
      echo "    differs only by tags that were deleted or pushed out of the newest 100; nothing to deliver"
    elif [[ $s_kind == thread && $stored == *" turn-end "* && $l_life == "$s_life" ]]; then
      echo "    a turn ended or is under way since the last check; one that ended is told at the next check"
    else
      echo "    DIFFERS. Expected to be delivered within a minute; rerun in two minutes to confirm."
    fi
  fi
done <<<"$active"

echo
echo "== Messages delivered in the last $DAYS days"
since=$(($(date +%s) - DAYS * 86400))
rows=$(sqlite3 -separator ' ' "$DB" "SELECT id, thread_id, ifnull(ended_at, ''), state FROM subscriptions WHERE created_at >= $since ORDER BY id")
declare -A logs
while read -r id thread ended kind lifecycle _; do
  [[ -z ${id:-} ]] && continue
  if [[ -z ${logs[$thread]+x} ]]; then
    logs[$thread]=$(bb thread log "$thread" --all --json 2>/dev/null |
      jq -r '.[] | select(.type == "client/turn/requested") | .data.input[]?.text // empty
             | select(startswith("[bb subscription #")) | gsub("\n"; " ")')
  fi
  msgs=$(grep -F "[bb subscription #$id]" <<<"${logs[$thread]}")
  echo "  #$id (thread $thread):"
  if [[ -n $msgs ]]; then sed 's/^/    /' <<<"$msgs"; else echo "    no messages"; fi
  dups=$(sort <<<"$msgs" | uniq -d)
  [[ -n $msgs && -n $dups ]] && problem "#$id delivered the same message more than once: $dups"
  if [[ -n $ended && $kind == change && $lifecycle != Open ]] && ! grep -q 'This subscription has ended' <<<"$msgs"; then
    problem "#$id ended as $lifecycle but its thread never got the ending message"
  fi
done <<<"$rows"

echo
if ((problems == 0)); then echo "OK: no problems found"; else echo "$problems problem(s) found"; exit 1; fi
