#!/usr/bin/env bash
set -euxo pipefail
out=$(realpath "${1:?Specify the fresh evidence directory created by prepare.sh}")
# Never replace original verification records.
test ! -e "$out/native.exit"
scratch=$(cat "$out/scratch-path.txt")
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
cd "$scratch/archive/_build/default/src/test"
unset RIZZO_REUSE_MODE RIZZO_LIST_PERFORMANCE RIZZO_TYPED_BACKEND RIZZO_PERCEUS
# Select existing functional cases. Skip malformed language inputs and runtime rejection.
./test_runner.exe test '^(ANF TESTS|BOOL OPERATOR TESTS|BUILTIN TESTS|CALLABLE REGRESSION TESTS|DEAD LET TESTS|DESTINATION BACKEND TESTS|INT OPERATOR TESTS|LAMBDA TESTS|LIFT TESTS|MAP2 TESTS|OWNERSHIP REGRESSION TESTS|RESET REUSE TESTS|RUNTIME LOOKUP TESTS|SIMPLE PATTERN TESTS|STRING TESTS|WINDOWS RUNTIME TESTS)$'
./test_runner.exe test '^COPY PROP TESTS$' 0-13
./test_runner.exe test '^END TO END TESTS$' 0-2,4-22
./test_runner.exe test '^LANGUAGE SERVICE TESTS$' 0-4,9-10,12-49
./test_runner.exe test '^PARSER/LEXER TESTS$' 0-9
./test_runner.exe test '^SOURCE UNIT TESTS$' 0-2,5-6
./test_runner.exe test '^location tracking$' 0,2,5-8
