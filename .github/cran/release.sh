#!/usr/bin/env bash
# Creates the public pre-release with the package and the text for CRAN's comment field, then
# status.sh updates the notes of all pre-releases.
#   - the same version again: the pre-release is replaced, unless CRAN is checking that version
#   - a version that is a normal release already (it is on CRAN) is never changed
# Input: PACKAGE, VERSION, GH_REPO, GH_TOKEN, GITHUB_SHA; dist/, release/
set -euo pipefail
source .github/cran/cran.sh

TAG="v$VERSION"
STATE=$(gh api "repos/$GH_REPO/releases/tags/$TAG" --jq 'if .prerelease then "pre-release" else "release" end' 2>/dev/null) || STATE=none

if [ "$STATE" = "release" ]; then
  echo "::error::The release $TAG exists already and is not a pre-release: raise the version in DESCRIPTION"
  exit 1
fi
if [ "$STATE" = "pre-release" ]; then
  QUEUE=0
  in_queue "$VERSION" || QUEUE=$?
  if [ "$QUEUE" = 2 ]; then
    echo "::error::CRAN does not answer, so it is unknown if $PACKAGE $VERSION is submitted already. Run this job again later"
    exit 1
  fi
  if [ "$QUEUE" = 0 ]; then
    echo "::warning::$PACKAGE $VERSION is in CRAN's queue. The pre-release was not replaced, so that its file stays the one that CRAN is checking. If CRAN does not accept it, raise the version"
    exit 0
  fi
  echo "Replacing the pre-release $TAG"
  gh release delete "$TAG" --yes --cleanup-tag
  sleep "${RELEASE_WAIT:-5}"
fi

gh release create "$TAG" --prerelease --latest=false --target "$GITHUB_SHA" --title "$PACKAGE $VERSION" \
  --notes-file release/notes.md "dist/${PACKAGE}_${VERSION}.tar.gz" release/cran-comments.txt

# Drafts of an earlier version of this workflow are not needed any more
gh api --paginate "repos/$GH_REPO/releases" \
  --jq ".[] | select(.draft and (.name | startswith(\"$PACKAGE \"))) | .id" |
while read -r ID; do
  echo "Removing the old draft $ID"
  gh api --method DELETE "repos/$GH_REPO/releases/$ID"
done

bash .github/cran/status.sh
