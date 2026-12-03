# Integrated spreadsheet benchmark

The three fresh builds passed the full native and Node spreadsheet oracle, plus the production browser DOM oracle. No timings were collected during preparation.

## Build matrix

| Mode | Compiler and runtime revision | Scalar continuations | Delay fusion | Tail replacement |
| --- | --- | --- | --- | --- |
| lean-ready | `7f8980f9f6bacd38d9bd1356e018d1415f64deb8` | unavailable | 0 | 0 |
| integrated-ready | `07cd28629c216d8244e5d52abdb98ba15a521766` | off | 0 | 0 |
| integrated-dense | `07cd28629c216d8244e5d52abdb98ba15a521766` | int | 1 | 1 |

All three use hybrid reuse, Perceus off, list both, typed backend off, scheduler 4, destination passing and automatic HO destination, deferred blocks, stable tail 2, and channel heads off. All use the identical frontend, host, model, tests and lock file from `7f8980f`. The compiler binaries came from the native validation worker's fresh builds. Their hashes are recorded in `compilers.sha256` inside the archive. The integrated compiler source matches the source consolidation f4dd6fb and remains byte-identical to 07cd286. The archive retains the toolchain versions, raw commands, preprocessor definitions, original source, generated C, native binaries, Wasm modules and production bundles.

| Mode | Production Wasm SHA-256 | Counted Wasm SHA-256 |
| --- | --- | --- |
| lean-ready | `102fd56a647c8b593def026051d0266218fa948cc8530005f19a3a656e649b03` | `9ec725401a7cc9e9884de7b38ab1a41d6af8d7a764e4295a417e8c6446058a3b` |
| integrated-ready | `b7bcea7de805b6aa3065dc7277dd414efe0c3ed40a5392b3083d2559b5173ff7` | `9652170e7d9539fff30bba236d86edded7cce5a3652b6e5ed41317062feccb59` |
| integrated-dense | `40771191dc10e1507c9351d00391754919a87a40d6aed37758546ba2a9d0553a` | `fb6ffdca3fda03016871a6f1fb18dda47cac152f31ee96ebe93e24fb8a40fbb8` |

The integrated default and dense builds each passed the complete web `npm test`: 35 Playwright tests; Wasm ABI checks including 20,480 signed updates, 190 list steps and snapshot growth; and the production and counted spreadsheet core tests. The separate native oracle passed all 60 cases: 128 and 1,280 rows, five scenarios, three profiles, and production and counted artifacts. The separate Node oracle passed 970 operations over 20 lifetimes per engine and counted/production mode. The shared workbook digest is `99fa33874cf9ddde78163a3a9307440a211368dc6666ea4d5f4fc7ee64e01f3e`. Chromium verified 344 DOM batches per JS and Wasm engine per bundle and checked the fetched Wasm hash. The shared DOM digest is `3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.

The representative todo check uses the existing DOM and React renderers with 500 initial rows and 12 actions per case. It verifies storage, state, rendering, reload and disposal. All six cases shared final-state digest `6ad1f765135882272696153885ba7b0bcb55113720046a62f4ddb37dd0f22b58`. This is not a JS engine comparison. The separate historic dashboard audit is not repeated here.

## Reproduction and timing

`prepared.tar.gz` contains exact production and counted artifacts and verification reports, not the dependency symlink. Its checksum is in `prepared.tar.gz.sha256`. The retained local path is in `scratch-path.txt`. A fresh preparation
copies the two exact compiler executables and writes their relative
`compilers.sha256`. The archive runner produces the compressed archive
and full regular-member manifest plus both outer SHA-256 pins. For a fresh build use the two freshly built compiler archives named in `prepare.sh`:

```sh
d=experiments/research-publication/benchmark
scratch=$(mktemp -d)/archive
"$d/prepare.sh" "$scratch" /tmp/rizzo-publication-native.Nkqt9s
"$d/todo-verify.sh" "$scratch"
evidence=$(mktemp -d)
"$d/archive.sh" "$scratch" "$evidence/prepared.tar.gz"
```

The initial source comparison detected an extra test runner placed in the integrated source directory by the native worker. The retry excluded only that helper, which is absent from the archived source. This was a setup failure, not a product test failure.

The timing wrapper requires explicit quiet-window confirmation. It runs native, Node, then browser serially, only on the verified production binaries. The forward and reverse mode orders are explicit. A final separate 500-row Todo control uses the same compiled model, with both DOM and React renderers and four warmup plus twelve retained cycles per action. It uses 21 warm samples by default with the original seeded dense, sparse, switch, churn and diamond scenarios at both sizes. Browser and Node include the paired JS control and record core, bridge, total and outer time. Native measures the existing host apply call. It does not measure browser paint or startup. No benchmark runs concurrently with verification, compilation or another benchmark.

```sh
d=experiments/research-publication/benchmark
scratch=$(cat "$d/scratch-path.txt")
out=$(mktemp -d)
PUBLICATION_QUIET_WINDOW=confirmed "$d/time.sh" "$scratch" "$out/forward" forward
PUBLICATION_QUIET_WINDOW=confirmed "$d/time.sh" "$scratch" "$out/reverse" reverse
```

Use a fresh result directory for each timing run. The browser suffix
is derived from the complete output path and checked before any
measurement. It cannot collide with the original forward/reverse
basename reports when a new output path is used. The wrapper records
that suffix in `browser-suffix.txt`. `PUBLICATION_PREFLIGHT_ONLY=1`
checks input pins, output availability and verification without running
benchmarks. The existing trace and browser timing methods and limitations are documented in `../../continuation-allocation/measurement/README.md` and `../../spreadsheet-dense-followup/baseline/README.md`.
