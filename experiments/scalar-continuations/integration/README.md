# Native integration

The shared compiler and test runner were built with the pinned OCaml
toolchain using `opam exec -- dune build src/bin/main.exe` and
`opam exec -- dune build src/test/test_runner.exe`. All four new
scalar continuation tests passed. The valid-case selection from the
prior continuation integration ran with scalar off and int independently,
175 tests per setting. Both passed. The selection omits error-diagnostic
tests and undefined arithmetic. The Windows test is a no-op on Linux.

The exact suite commands are in native.sh, binary hashes in binaries.sha256
and output in native-suite.log.gz. To reproduce without overwriting the
retained evidence, run from the repository root after building the test
runner:

```sh
out=$(mktemp /tmp/rizzo-scalar-native.XXXXXX)
bash experiments/scalar-continuations/integration/native.sh > "$out" 2>&1
```

No timing or remote operations occurred.
