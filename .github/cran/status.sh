#!/usr/bin/env bash
# Brings the pre-releases up to date with CRAN:
#   - the version is on CRAN: it becomes a normal release, marked "Latest"
#   - a newer version was made, and this one never came to CRAN: a note says so, and it stays
#     a pre-release
#   - otherwise: a note says whether the version is submitted
# Input: DESCRIPTION (name of the package), GH_REPO, GH_TOKEN
set -euo pipefail
source .github/cran/cran.sh

if ! CURRENT=$(current_version); then
  echo "::warning::CRAN does not answer: the releases stay as they are"
  exit 0
fi
echo "$PACKAGE on CRAN: ${CURRENT:-not published}"

# Puts the note at the top of the release text, in place of the earlier note
note() {
  local tag=$1 text=$2 old new
  old=$(gh api "repos/$GH_REPO/releases/tags/$tag" --jq '.body // ""' | tr -d '\r')
  new=$(printf '<!-- cran-status -->\n> %s\n<!-- /cran-status -->\n' "$text"
        sed '/^<!-- cran-status -->$/,/^<!-- \/cran-status -->$/d' <<< "$old")
  if [ "$new" != "$old" ]; then
    printf '%s\n' "$new" > /tmp/notes.md
    gh release edit "$tag" --notes-file /tmp/notes.md > /dev/null
  fi
}

LIST=$(gh api --paginate "repos/$GH_REPO/releases" \
  --jq ".[] | select((.draft | not) and (.name | startswith(\"$PACKAGE \"))) | [.tag_name, .prerelease] | @tsv")
NEWEST=$(cut -f1 <<< "$LIST" | sed 's/^v//' | sort -V | tail -n 1)
if [ -n "$CURRENT" ]; then
  UNTIL="\`install.packages(\"$PACKAGE\")\` installs version $CURRENT."
else
  UNTIL="The package is not on CRAN yet."
fi

while IFS=$'\t' read -r TAG PRE; do
  if [ "$PRE" != "true" ]; then continue; fi
  VERSION=${TAG#v}
  case $(was_published "$VERSION") in
    yes)
      echo "$TAG: on CRAN, becomes a release"
      note "$TAG" "✅ **On CRAN:** https://CRAN.R-project.org/package=$PACKAGE"
      if [ "$VERSION" = "$CURRENT" ]; then LATEST=true; else LATEST=false; fi
      gh release edit "$TAG" --prerelease=false --latest=$LATEST > /dev/null
      ;;
    no)
      if [ "$VERSION" != "$NEWEST" ]; then
        echo "$TAG: not on CRAN, replaced by $NEWEST"
        note "$TAG" "❌ **Not published on CRAN**, replaced by [version $NEWEST](https://github.com/$GH_REPO/releases/tag/v$NEWEST)."
      elif in_queue "$VERSION"; then
        echo "$TAG: submitted, in CRAN's queue"
        note "$TAG" "⏳ **Submitted to CRAN**, not accepted yet. $UNTIL"
      else
        echo "$TAG: not on CRAN and not in the queue"
        note "$TAG" "⏳ **Not on CRAN yet.** This version passed all checks and is ready for the submission. $UNTIL"
      fi
      ;;
    *) echo "::warning::$TAG: CRAN does not answer, nothing changed" ;;
  esac
done <<< "$LIST"
