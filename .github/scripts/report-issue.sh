#!/bin/bash
# Keep one open issue per title: create it, or comment if its text has changed.
# usage: report-issue.sh open TITLE BODY_FILE | report-issue.sh close TITLE
# Needs GH_TOKEN and GH_REPO.
set -euo pipefail
action=$1 title=$2
number=$(TITLE="$title" gh api --method GET "repos/$GH_REPO/issues" \
  -f state=open -f creator='github-actions[bot]' -f per_page=100 \
  --jq 'map(select(.title == env.TITLE)) | .[0].number // empty')
case "$action" in
  open)
    if [ -n "$number" ]; then
      old=$(gh api "repos/$GH_REPO/issues/$number" --jq .body | tr -d '\r')
      if [ "$old" != "$(cat "$3")" ]; then
        gh issue edit "$number" --body-file "$3"
        gh issue comment "$number" --body "The problems have changed; see the updated description."
      fi
    else
      gh issue create --title "$title" --body-file "$3"
    fi ;;
  close)
    if [ -n "$number" ]; then
      gh issue close "$number" --comment "Fixed: the latest run found no problems."
    fi ;;
  *) echo "unknown action: $action" >&2; exit 2 ;;
esac
