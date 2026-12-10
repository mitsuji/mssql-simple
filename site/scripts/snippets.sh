#!/usr/bin/env bash
# Extract the snippets of the examples ("-- snippet:NAME" ... "-- end") into
# _includes/snippets/<example>/<NAME>.md, as fenced Haskell blocks with the
# common indentation removed, and <NAME>.hs, the code alone (to be put in a
# larger block). An SQL file of an example (examples/<example>/<NAME>.sql)
# becomes <NAME>-sql.md, a fenced SQL block of the whole file. Run from
# anywhere; the site includes them with
#   {% include snippets/simple/connect.md %}
set -euo pipefail
site="$(cd "$(dirname "$0")/.." && pwd)"
out="$site/_includes/snippets"
rm -rf "$out"
for src in "$site"/examples/*/*.hs; do
  example="$(basename "$(dirname "$src")")"
  [ "$example" = common ] && continue
  mkdir -p "$out/$example"
  awk -v dir="$out/$example" -v src="${src#$site/}" '
    function flush(   i, ind, min, f) {
      min = -1
      for (i = 1; i <= n; i++) if (lines[i] ~ /[^ ]/) {
        match(lines[i], /^ */); ind = RLENGTH
        if (min < 0 || ind < min) min = ind
      }
      f = dir "/" name ".md"; h = dir "/" name ".hs"
      print "```haskell" > f
      for (i = 1; i <= n; i++) { print substr(lines[i], min + 1) > f; print substr(lines[i], min + 1) > h }
      print "```" > f
      close(f); close(h)
    }
    /^ *-- snippet:/ { sub(/^ *-- snippet:/, ""); name = $0; n = 0; inside = 1; next }
    /^ *-- end *$/ && inside { flush(); inside = 0; next }
    inside { lines[++n] = $0 }
    END { if (inside) { print src ": snippet " name " has no end" > "/dev/stderr"; exit 1 } }
  ' "$src"
done
for src in "$site"/examples/*/*.sql; do
  [ -e "$src" ] || continue
  example="$(basename "$(dirname "$src")")"
  mkdir -p "$out/$example"
  { echo '```sql'; cat "$src"; echo '```'; } > "$out/$example/$(basename "$src" .sql)-sql.md"
done
find "$out" -name '*.md' | sort | sed "s|^$site/||"
