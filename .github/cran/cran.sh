# Functions for release.sh and status.sh: what does CRAN say about a version of the package?

CRAN=${CRAN:-https://cran.r-project.org}
PACKAGE=${PACKAGE:-$(sed -n 's/^Package:[[:space:]]*//p' DESCRIPTION | tr -d '\r')}

# HTTP status of an address (000: no answer)
http_status() { curl -s -o /dev/null --max-time 60 --retry 3 -w '%{http_code}' "$1" || true; }

# The version on CRAN now; empty if there is none. Fails if CRAN does not answer
current_version() {
  local list
  list=$(mktemp)
  curl -fsSL --max-time 120 --retry 3 -o "$list" "$CRAN/src/contrib/PACKAGES" || return 1
  awk -v p="$PACKAGE" '$1 == "Package:" {f = ($2 == p)} f && $1 == "Version:" {print $2; exit}' "$list"
}

# Was this version ever published on CRAN? Prints yes, no or unknown
was_published() {
  if [ "$1" = "$CURRENT" ]; then echo yes; return; fi
  case $(http_status "$CRAN/src/contrib/Archive/$PACKAGE/${PACKAGE}_$1.tar.gz") in
    200) echo yes ;;
    404) echo no ;;
    *) echo unknown ;;
  esac
}

# Is this version in CRAN's queue (submitted, no decision yet)? The queue consists of folders
# (pretest, inspect, waiting, ...); 'archive' holds the files that are no longer in it.
# Returns 0 (yes), 1 (no) or 2 (CRAN does not answer)
in_queue() {
  local file="${PACKAGE}_$1.tar.gz" page folder
  page=$(curl -fsSL --max-time 60 --retry 3 "$CRAN/incoming/") || return 2
  if grep -qF "$file" <<< "$page"; then return 0; fi
  for folder in $(grep -oE 'href="[A-Za-z]+/"' <<< "$page" | cut -d'"' -f2 | grep -v '^archive/$'); do
    page=$(curl -fsSL --max-time 60 --retry 3 "$CRAN/incoming/$folder") || continue
    if grep -qF "$file" <<< "$page"; then return 0; fi
  done
  return 1
}
