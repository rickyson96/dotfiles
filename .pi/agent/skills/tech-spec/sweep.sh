#!/usr/bin/env bash
# Structural sweep over a spec. Usage: bash sweep.sh .scratch/specs/<slug>/tech-spec.md
# Exits 0 when clean, 1 when any check hits, 2 when it could not run.
#
# This checks only what a reader cannot fake and a sub-agent will not measure:
# shape, length, diagrams, and code references. Word-level slop lives in the ban
# table in PROSE.md and is caught by the reading pass.
set -uo pipefail

F=${1:?usage: sweep.sh <path-to-tech-spec.md>}
[ -r "$F" ] || { echo "sweep: cannot read $F" >&2; exit 2; }
command -v rg >/dev/null || { echo "sweep: rg not installed, nothing was checked" >&2; exit 2; }

R=$(mktemp -t spec-refs.XXXXXX) || exit 2
S=$(mktemp -t spec-spans.XXXXXX) || exit 2
MMD=""
trap 'rm -f "$R" "$S"; [ -n "$MMD" ] && rm -rf "$MMD"' EXIT

hits=0

# A fenced block closes only on a fence of the same character, at least as long
# as the one that opened it. Mixing ``` and ~~~ nests correctly.
fence_state='
  stripped = $0; sub(/^[ \t]*/, "", stripped)
  isfence = 0
  if (stripped ~ /^```+/) { fchar = "`"; isfence = 1 }
  else if (stripped ~ /^~~~+/) { fchar = "~"; isfence = 1 }
  if (isfence) {
    fence = stripped; sub(/[^`~].*$/, "", fence); flen = length(fence)
    if (!inblk) { inblk = 1; openchar = fchar; openlen = flen; opened = 1 }
    else if (fchar == openchar && flen >= openlen) { inblk = 0; closed = 1 }
  }
'

# Copy 1: fenced code blanked, line numbers preserved, URLs removed so host:port
# never reads as file:line. Inline backticks survive, since paths live in them.
awk "
  { opened = 0; closed = 0; $fence_state
    if (isfence || inblk || closed) { print \"\"; next }
    line = \$0
    gsub(/https?:\/\/[^ )\`\]]*/, \"\", line)
    print line
  }
" "$F" > "$R"

# Copy 2: the contents of inline code spans, tagged with their source line.
awk "
  { opened = 0; closed = 0; $fence_state
    if (isfence || inblk || closed) next
    rest = \$0
    while (match(rest, /\`[^\`]+\`/)) {
      span = substr(rest, RSTART + 1, RLENGTH - 2)
      rest = substr(rest, RSTART + RLENGTH)
      if (span ~ / / && span !~ /[A-Za-z0-9_]\(/) continue
      if (span ~ /^[-\$\/<]/) continue
      if (span ~ /^(iOS|iPadOS|macOS|tvOS|watchOS|jQuery|eBPF|gRPC|npm|npx|pnpm|nginx|xargs)\$/) continue
      print NR \":\" span
    }
  }
" "$F" > "$S"

scan() { # scan <file> <label> <rg-args...>
  local target=$1 label=$2 out rc numbering=-n
  shift 2
  [ "$target" = "$S" ] && numbering=-N   # the span file carries its own line number
  out=$(rg --no-config "$numbering" "$@" "$target")
  rc=$?
  [ "$rc" -eq 1 ] && return 0
  if [ "$rc" -ne 0 ]; then
    echo "sweep: rg failed (exit $rc) on '$label'" >&2
    hits=1
    return 0
  fi
  hits=1
  printf '\n## %s\n%s\n' "$label" "$out"
}

# Only the user may approve a code reference, so this is the rule's only teeth.
scan "$R" 'code reference (name the component, not the file)' \
  -i '([a-z0-9_.-]+/)+[a-z0-9_.-]+\.[a-z]{1,6}\b|\bline [0-9]+\b|[a-z0-9_.-]+\.[a-z]{1,6}:[0-9]+\b|\b[a-z0-9_-]+\.(ts|tsx|js|jsx|mjs|py|go|rb|rs|java|kt|php|cpp|cs|swift|sql|el|sh|bash|yml|yaml|json|toml|proto|tf|vue|svelte|scala|ex|lua|dart)\b'

# snake_case and UPPER_CASE pass: they are usually config keys, statuses and error codes.
# camelCase inside a route or a hyphenated flag passes for the same reason.
scan "$S" 'function name (say the capability instead)' \
  '\w+\(|^[0-9]+:([A-Za-z0-9_]+\.)*[a-z]+[A-Z][A-Za-z0-9]*(\.[A-Za-z0-9_]+)*$'

scan "$R" 'deliberation (state what we will do; the reasoning lives in the digest)' \
  -i '(^#{1,6}[ \t]*decisions?[ \t]*#*$|alternatives? considered|decision log|we (chose|rejected|picked|went with) .*(over|instead of|rather than)|was (chosen|rejected) (over|because))'

# Mermaid blocks must compile. A missing toolchain reports SKIPPED rather than
# failing every block, so a dead browser never sends you rewriting valid diagrams.
mermaid_check() {
  local f n=0 bad=0 cand out line detail
  command -v mmdc >/dev/null || { printf '\n## mermaid: SKIPPED (mmdc not installed)\n'; return 0; }

  if [ -z "${PUPPETEER_EXECUTABLE_PATH:-}" ]; then
    for cand in /usr/bin/google-chrome /usr/bin/chromium-browser /usr/bin/chromium; do
      [ -x "$cand" ] && { export PUPPETEER_EXECUTABLE_PATH="$cand"; break; }
    done
  fi

  MMD=$(mktemp -d -t spec-mmd.XXXXXX) || return 0
  awk -v d="$MMD" "
    { opened = 0; closed = 0; $fence_state
      if (opened && stripped ~ /^(\`\`\`+|~~~+)[ \t]*mermaid[ \t]*\$/) { inmmd = 1; n++; start = NR; f = sprintf(\"%s/%03d.mmd\", d, n); next }
      if (closed && inmmd) { inmmd = 0; print start > (f \".line\"); close(f \".line\"); close(f); next }
      if (inmmd) { line = \$0; sub(/^[ \t]*/, \"\", line); print line > f }
    }
  " "$F"

  [ -e "$MMD/001.mmd" ] || return 0

  printf 'graph TD\n  A --> B\n' > "$MMD/canary.mmd"
  if ! mmdc -i "$MMD/canary.mmd" -o "$MMD/canary.svg" -q >/dev/null 2>&1; then
    printf '\n## mermaid: SKIPPED (no usable browser for mmdc)\n'
    return 0
  fi

  n=0
  for f in "$MMD"/[0-9]*.mmd; do
    n=$((n + 1))
    if ! out=$(mmdc -i "$f" -o "$f.svg" -q 2>&1); then
      [ "$bad" -eq 0 ] && printf '\n## mermaid blocks that do not compile\n'
      bad=1
      hits=1
      line=$(cat "$f.line" 2>/dev/null || echo '?')
      detail=$(printf '%s' "$out" | grep -iE 'error|expecting' | head -2 | tr '\n' ' ')
      [ -z "$detail" ] && detail=$(printf '%s' "$out" | head -2 | tr '\n' ' ')
      printf 'line %s: %s\n' "$line" "$detail"
    fi
  done
  [ "$bad" -eq 0 ] && echo "mermaid: $n block(s) compile"
  return 0
}

# The section that explains behaviour carries a diagram. Subsections count toward their parent,
# and a mermaid fence shown as an example inside a longer fence does not count.
diagram_first() {
  local out
  out=$(awk "
    { opened = 0; closed = 0; $fence_state
      if (opened && want && stripped ~ /^(\`\`\`+|~~~+)[ \t]*mermaid[ \t]*\$/) seen = 1
      if (isfence || inblk || closed) next
    }
    /^#{1,6}[ \t]/ {
      h = \$0; d = index(h, \" \") - 1
      sub(/^#+[ \t]*/, \"\", h); sub(/[ \t#]+\$/, \"\", h); sub(/^[^A-Za-z0-9]+/, \"\", h)
      if (want && d <= wantdepth) {
        if (!seen) printf \"line %d: %s carries no diagram\n\", secline, sec
        want = 0
      }
      if (tolower(h) ~ /high level flow|service diagram|architecture|^design\$|^flow\$|how it fits|how it works/) {
        want = 1; wantdepth = d; sec = h; secline = NR; seen = 0
      }
      next
    }
    END { if (want && !seen) printf \"line %d: %s carries no diagram\n\", secline, sec }
  " "$F")
  [ -z "$out" ] && return 0
  hits=1
  printf '\n## structural section without a diagram\n%s\n' "$out"
}

# Required sections exist, and Risks is a two-column table or an explicit none.
# A section may be a heading or a bold-lead bullet, since the format uses both.
structure_check() {
  local out
  out=$(awk '
    function seen_name(h) {
      if (h ~ /open question/) oq = 1
      if (h ~ /acceptance criteria/) ac = 1
    }
    /^#{1,6}[ \t]/ {
      h = tolower($0); d = index(h, " ") - 1
      sub(/^#+[ \t]*/, "", h); sub(/[ \t#]+$/, "", h); sub(/^[^a-z0-9]+/, "", h)
      if (inrisk && d <= riskdepth && !tbl) print "Risks carries no Risk / What we do table and no explicit none"
      if (inrisk && d <= riskdepth) inrisk = 0
      seen_name(h)
      if (h ~ /^risks?$/ || h ~ /^risks? (and|&) [a-z]+$/ || h ~ /^risk register$/) {
        risk = 1; inrisk = 1; riskdepth = d; tbl = 0
      }
      next
    }
    /^[ \t]*[-*+][ \t]*\*\*/ {
      b = tolower($0)
      sub(/^[ \t]*[-*+][ \t]*\*\*/, "", b)
      sub(/\*\*.*$/, "", b)
      seen_name(b)
    }
    inrisk && tolower($0) ~ /^[ \t]*\|[ \t]*risk[ \t]*\|[ \t]*(what we do|mitigation)[ \t]*\|/ { tbl = 1 }
    inrisk && tolower($0) ~ /^[ \t]*(none|no risks|no risk\b)/ { tbl = 1 }
    END {
      if (inrisk && !tbl) print "Risks carries no Risk / What we do table and no explicit none"
      if (!risk) print "no Risks section"
      if (!oq) print "no Open Questions section"
      if (!ac) print "no Acceptance Criteria section"
    }
  ' "$F")
  [ -z "$out" ] && return 0
  hits=1
  printf '\n## structure\n%s\n' "$out"
}

# Problem is three sentences at most, and no paragraph anywhere is a wall of text.
prose_density() {
  local out
  out=$(awk "
    function flush_para() {
      if (words > 80) printf \"line %d: paragraph runs %d words; draw it, list it, or split it\n\", parastart, words
      words = 0; parastart = 0
    }
    { opened = 0; closed = 0; $fence_state
      if (isfence || inblk || closed) { flush_para(); next }
    }
    /^#{1,6}[ \t]/ {
      flush_para()
      h = tolower(\$0); d = index(h, \" \") - 1
      sub(/^#+[ \t]*/, \"\", h); sub(/[ \t#]+\$/, \"\", h); sub(/^[^a-z0-9]+/, \"\", h)
      if (inprob && d <= probdepth) {
        if (sent > 3) printf \"line %d: Problem runs %d sentences; three at most\n\", probline, sent
        inprob = 0
      }
      if (h ~ /^problem/) { inprob = 1; probdepth = d; probline = NR; sent = 0 }
      next
    }
    /^[ \t]*\$/ { flush_para(); next }
    /^[ \t]*([-+|>]|[*][^*]|[0-9]+[.)][ \t])/ { flush_para(); next }
    {
      if (parastart == 0) parastart = NR
      words += NF
      if (inprob) { t = \$0; sent += gsub(/[.!?]+([ \t]|\$)/, \"\", t) }
    }
    END {
      flush_para()
      if (inprob && sent > 3) printf \"line %d: Problem runs %d sentences; three at most\n\", probline, sent
    }
  " "$F")
  [ -z "$out" ] && return 0
  hits=1
  printf '\n## prose density\n%s\n' "$out"
}

mermaid_check
diagram_first
structure_check
prose_density

if [ "$hits" -eq 0 ]; then
  echo "sweep: clean - $F"
else
  printf '\nsweep: hits above. Rewrite, delete, or record a named exemption for each, then re-run.\n'
fi
exit "$hits"
