#!/usr/bin/env bash
# Parse cobertura XML and show uncovered line ranges per file with source context
set -euo pipefail

XML="${1:-/tmp/cov.xml}"

# Extract per-file uncovered lines using awk on the XML
awk '
/<class / {
  match($0, /filename="([^"]*)"/, m)
  filename = m[1]
}
/<line / {
  match($0, /number="([0-9]+)"/, num)
  match($0, /hits="([0-9]+)"/, hit)
  linenum = num[1] + 0
  hits = hit[1] + 0
  if (hits == 0) {
    uncov_count[filename]++
    uncovered_lines[filename, uncov_count[filename]] = linenum
  }
  total_count[filename]++
}
END {
  for (f in total_count) {
    total = total_count[f]
    uncov = (f in uncov_count) ? uncov_count[f] : 0
    cov = total - uncov
    pct = (total > 0) ? (cov * 100 / total) : 100
    if (uncov == 0) continue
    printf "\n=== %s (%d/%d = %.0f%% covered) ===\n", f, cov, total, pct
    printf "Uncovered lines: "
    for (i = 1; i <= uncov; i++) {
      if (i > 1) printf ","
      printf "%d", uncovered_lines[f, i]
    }
    printf "\n"
  }
}
' "$XML"

echo ""
echo "=== Annotated source for uncovered regions ==="
echo ""

# For each file with gaps, show the uncovered source lines with context
for file in lib/translate.ml lib/emit.ml lib/runtime.ml lib/name_mangling.ml; do
  [ -f "$file" ] || continue

  # Get uncovered line numbers for this file
  uncov=$(awk -v fname="$file" '
    /<class / { match($0, /filename="([^"]*)"/, m); cur = m[1] }
    /<line / && cur == fname {
      match($0, /number="([0-9]+)"/, num)
      match($0, /hits="([0-9]+)"/, hit)
      if (hit[1] + 0 == 0) printf "%d\n", num[1]
    }
  ' "$XML" | sort -n)

  [ -z "$uncov" ] && continue

  total=$(awk -v fname="$file" '
    /<class / { match($0, /filename="([^"]*)"/, m); cur = m[1] }
    /<line / && cur == fname { count++ }
    END { print count }
  ' "$XML")

  missed=$(echo "$uncov" | wc -l)
  hit=$((total - missed))

  echo "--- $file ($hit/$total covered, $missed uncovered) ---"

  # Show uncovered lines with 1 line of context, grouped into regions
  echo "$uncov" | while read line; do
    sed -n "$((line))p" "$file" | awk -v n="$line" '{ printf "  %4d- %s\n", n, $0 }'
  done
  echo ""
done
