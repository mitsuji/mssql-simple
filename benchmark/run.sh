#!/bin/bash
# Run every benchmark RUNS times for 1, 2, 3, 4 and 10 threads and print a
# Markdown table of the median wall times in milliseconds.
#
#   MSSQL_HOST=... MSSQL_PASSWORD=... ./run.sh            the default set
#   BENCH_TLS=1 ./run.sh                                   the whole session encrypted
#   ./run.sh "mssql-simple select" "odbc select"           some of them
#
# The programs are looked up in BIN (default: bin/, see build.sh). The insert
# benchmarks empty dbo.inserts before each run, with the sqlcmd of SQLCMD
# (default: sqlcmd; for example "docker exec mssql /opt/mssql-tools18/bin/sqlcmd").
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
BIN=${BIN:-$here/bin}
RUNS=${RUNS:-10}
THREADS=${THREADS:-"1 2 3 4 10"}
SQLCMD=${SQLCMD:-sqlcmd}

# label | program and benchmark | environment
default_set=(
  "msodbcsql18 select|odbc select|"
  "FreeTDS (db-lib) select|freetds select|"
  "odbc (Haskell) select|odbc-bench select|"
  "mssql-simple select|mssql-simple-bench select|"
  "msodbcsql18 insert|odbc insert|"
  "msodbcsql18 insert, prepared|odbc insert-prepared|"
  "FreeTDS (db-lib) insert|freetds insert|"
  "odbc (Haskell) insert|odbc-bench insert|"
  "mssql-simple insert|mssql-simple-bench insert|"
  "msodbcsql18 insert, array of parameters|odbc insert-array|"
  "mssql-simple insert, TVP|mssql-simple-bench insert-tvp|"
  "FreeTDS (db-lib) bulk copy|freetds bulk|"
  "mssql-simple bulkInsert|mssql-simple-bench bulk|"
)

if [ $# -gt 0 ]; then
  set_=()
  for a in "$@"; do set_+=("$a|$a|"); done
else
  set_=("${default_set[@]}")
fi

truncate_inserts() {
  $SQLCMD -S "${MSSQL_HOST:-localhost},${MSSQL_PORT:-1433}" -U "${MSSQL_USER:-sa}" \
    -P "$MSSQL_PASSWORD" -C -d bench -b -Q "TRUNCATE TABLE dbo.inserts" >/dev/null
}

median() { sort -n | awk '{ a[NR] = $1 } END { print (NR % 2) ? a[(NR + 1) / 2] : int((a[NR / 2] + a[NR / 2 + 1]) / 2 + 0.5) }'; }

printf "| threads |"; for t in $THREADS; do printf " %s |" "$t"; done; echo
printf "|---|"; for t in $THREADS; do printf -- "---:|"; done; echo
for entry in "${set_[@]}"; do
  IFS='|' read -r label cmd _ <<<"$entry"
  read -r prog bench <<<"$cmd"
  printf "| %s |" "$label"
  for t in $THREADS; do
    times=()
    for _ in $(seq "$RUNS"); do
      case $bench in insert*|bulk) truncate_inserts ;; esac
      times+=("$("$BIN/$prog" "$bench" "$t")")
    done
    printf " %s |" "$(printf "%s\n" "${times[@]}" | median)"
  done
  echo
done
