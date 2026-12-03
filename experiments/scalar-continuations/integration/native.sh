#!/usr/bin/env bash
set -euxo pipefail
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
here=$(cd "$(dirname "$0")" && pwd)
repo=$(git -C "$here" rev-parse --show-toplevel)
cd "$repo/_build/default/src/test"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS
for mode in off int; do
  export RIZZO_SCALAR_CONTINUATIONS="$mode"
  ./test_runner.exe test '^(ANF TESTS|BOOL OPERATOR TESTS|BUILTIN TESTS|CALLABLE REGRESSION TESTS|DEAD LET TESTS|DESTINATION BACKEND TESTS|SCALAR CONTINUATIONS TESTS|INT OPERATOR TESTS|LAMBDA TESTS|LIFT TESTS|MAP2 TESTS|OWNERSHIP REGRESSION TESTS|RESET REUSE TESTS|RUNTIME LOOKUP TESTS|SIMPLE PATTERN TESTS|STRING TESTS|WINDOWS RUNTIME TESTS)$'
  ./test_runner.exe test '^COPY PROP TESTS$' 0-13
  ./test_runner.exe test '^END TO END TESTS$' 0-2,4-22
  ./test_runner.exe test '^LANGUAGE SERVICE TESTS$' 0-4,9-10,12-49
  ./test_runner.exe test '^PARSER/LEXER TESTS$' 0-9
  ./test_runner.exe test '^SOURCE UNIT TESTS$' 0-2,5-6
  ./test_runner.exe test '^location tracking$' 0,2,5-8
done
