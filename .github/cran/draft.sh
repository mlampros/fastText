#!/usr/bin/env bash
# Creates the draft release with the package and the text for CRAN. An older draft of the same
# package (an earlier push, or a version that CRAN did not accept) is replaced.
# Published releases are never changed.
# Input: PACKAGE, VERSION, GH_REPO, GH_TOKEN, GITHUB_SHA; dist/, release/
set -euo pipefail

TAG="v$VERSION"
if gh api "repos/$GH_REPO/releases/tags/$TAG" --silent 2>/dev/null; then
  echo "::error::The release $TAG is already published: raise the version in DESCRIPTION"
  exit 1
fi

gh api --paginate "repos/$GH_REPO/releases" \
  --jq ".[] | select(.draft and (.name | startswith(\"$PACKAGE \"))) | .id" |
while read -r ID; do
  echo "Removing the older draft $ID"
  gh api --method DELETE "repos/$GH_REPO/releases/$ID"
done

gh release create "$TAG" --draft --target "$GITHUB_SHA" --title "$PACKAGE $VERSION" \
  --notes-file release/notes.md "dist/${PACKAGE}_${VERSION}.tar.gz" release/cran-comments.txt
