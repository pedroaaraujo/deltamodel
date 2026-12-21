#!/bin/sh
set -eu
mkdir -p /tmp/deltamodel-build
UNITS="-Fusrc -Fusrc/orm -Fusrc/orm/dialects -Fusrc/orm/drivers"
set_url() {
  case "$1" in
    postgresql) export DELTAMODEL_TEST_URL='postgresql://dm:dm_test_only@127.0.0.1:5432/dm';;
    mysql) export DELTAMODEL_TEST_URL='mysql://dm:dm_test_only@127.0.0.1:3306/dm';;
    firebird) export DELTAMODEL_TEST_URL=${FIREBIRD_TEST_URL:-firebird://SYSDBA:dm_test_only@127.0.0.1:3050//var/lib/firebird/data/dm.fdb};;
    sqlite) export DELTAMODEL_TEST_URL='sqlite:///:memory:';;
    mssql) export DELTAMODEL_TEST_URL='mssql://sa:Dm_test_only1@127.0.0.1:1433/master';;
  esac
}
# Wait for slow servers (MSSQL and Oracle take minutes to accept logins).
export DELTAMODEL_TEST_WAIT=${DELTAMODEL_TEST_WAIT:-30}
result=0
if [ "${SKIP_TESTS:-}" != 1 ]; then
  for suite in test_suite test_migrations test_migrations_integration test_autoincrement test_autoincrement_integration; do
    if ! fpc -B -FE/tmp/deltamodel-build -FU/tmp/deltamodel-build $UNITS "tests/$suite.lpr" > "/tmp/$suite-build.log" 2>&1; then
      cat "/tmp/$suite-build.log"
      exit 1
    fi
  done
  /tmp/deltamodel-build/test_suite
  /tmp/deltamodel-build/test_migrations
  /tmp/deltamodel-build/test_autoincrement
  for backend in ${TEST_BACKENDS:-postgresql mysql firebird sqlite}; do
    set_url "$backend"
    echo "BACKEND $backend"
    /tmp/deltamodel-build/test_migrations_integration || result=1
    # The auto increment suite predates MSSQL and Oracle support here.
    case "$backend" in
      mssql) ;;
      *) /tmp/deltamodel-build/test_autoincrement_integration || result=1;;
    esac
  done
fi
if [ "${RUN_BENCH:-}" = 1 ]; then
  # Same benchmark source, current tree ("after") and, when mounted at /before,
  # an older revision ("before").
  if ! fpc -B -FE/tmp/deltamodel-build -FU/tmp/deltamodel-build $UNITS tests/bench_preparedb.lpr > /tmp/bench-build.log 2>&1; then
    cat /tmp/bench-build.log; exit 1
  fi
  if [ -d /before ]; then
    mkdir -p /tmp/bench-before
    if ! fpc -B -FE/tmp/bench-before -FU/tmp/bench-before -Fu/before/src -Fu/before/src/orm \
        -Fu/before/src/orm/dialects -Fu/before/src/orm/drivers tests/bench_preparedb.lpr > /tmp/bench-before-build.log 2>&1; then
      cat /tmp/bench-before-build.log; exit 1
    fi
  fi
  for backend in ${TEST_BACKENDS:-postgresql mysql firebird sqlite}; do
    set_url "$backend"
    echo "BENCH BACKEND $backend"
    n=0
    while [ "$n" -lt "${BENCH_REPEAT:-1}" ]; do
      n=$((n+1))
      if [ -d /before ]; then
        echo "BENCH VARIANT before run $n"
        /tmp/bench-before/bench_preparedb || result=1
      fi
      echo "BENCH VARIANT after run $n"
      /tmp/deltamodel-build/bench_preparedb || result=1
    done
  done
fi
exit "$result"
