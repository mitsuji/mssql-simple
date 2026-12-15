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

# The benchmarks take turns: for each number of threads, every benchmark runs
# once, then every benchmark again, RUNS times. The changes of the load of
# the machine fall on all of them alike, so that they can be compared.
declare -A times
for t in $THREADS; do
  for r in $(seq "$RUNS"); do
    for i in "${!set_[@]}"; do
      IFS='|' read -r _ cmd _ <<<"${set_[$i]}"
      read -r prog bench <<<"$cmd"
      case $bench in insert*|bulk) truncate_inserts ;; esac
      times[$i,$t]+="$("$BIN/$prog" "$bench" "$t") "
    done
  done
done

printf "| threads |"; for t in $THREADS; do printf " %s |" "$t"; done; echo
printf "|---|"; for t in $THREADS; do printf -- "---:|"; done; echo
for i in "${!set_[@]}"; do
  IFS='|' read -r label _ _ <<<"${set_[$i]}"
  printf "| %s |" "$label"
  for t in $THREADS; do
    printf " %s |" "$(printf "%s\n" ${times[$i,$t]} | median)"
  done
  echo
done
