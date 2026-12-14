#!/bin/bash
# Build the benchmark programs into bin/.
#
# Needs a C compiler, unixODBC (unixodbc-dev), the Microsoft ODBC Driver for
# SQL Server (msodbcsql18), FreeTDS (freetds-dev; tdsodbc for its ODBC
# driver) and cabal with GHC.
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
mkdir -p "$here/bin"
cc=${CC:-cc}
$cc -O2 -Wall -o "$here/bin/odbc" "$here/c/odbc.c" -lodbc -lpthread
$cc -O2 -Wall -o "$here/bin/freetds" "$here/c/freetds.c" -lsybdb -lpthread
(cd "$here/haskell" && cabal build all && \
  for e in mssql-simple-bench odbc-bench; do cp "$(cabal list-bin "$e")" "$here/bin/"; done)
