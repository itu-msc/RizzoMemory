# Direct retained dispatch verification

Base commit: `74ca09f`. The experiment changes only scratch runtime
copies. It uses the cumulative B runtime patch, the direct runtime patch,
and the exact previous combined metadata lookup. No product sources
changed. No elapsed benchmark samples were collected.

## Native and Node regression

[regression.py](regression.py) uses the pinned historical compiler,
[model](../../tail-replacement/regression/model.rizz),
[driver](../../tail-replacement/regression/driver.c) and
independent exact stdout oracle. It checks original generated C against
the historical archive before applying the exact previous B metadata
merger. The merged C matches the prior B regression bytes. The same
merger reproduces the workbook B C byte for byte. Both runtime patches
reproduce the feasibility heaps byte for byte.

The primary regression passes 52 execution rows, 26 native
ASan/UBSan/leak runs and 26 Node Wasm assertion runs. It tests B and
direct on the same active Int/destination/fusion/retention configuration
in schedulers 0, 1, 2, 3 and 4. Each active row records 38 replacement
hits. The controls independently disable scalar specialization,
destination, fusion and retention in schedulers 0 and 4. All 26
B/direct pairs match the independent stdout oracle and agree on hit
counts. Twenty pairs also match the previously archived B rows.
The 112 commands exit successfully with empty stderr.

The driver is unchanged for modes 0 and 4. For modes 1, 2 and 3 the
archived indexed-driver.c extends the historical ready4 edge-count and
source-edge assertions to all nonzero schedulers. It checks
rz_heap_transitioning only where that field exists. The event
sequence, expected values, lifetime checks and oracle are unchanged.
Mode 3 uses stable-tail setting 2; modes 1 and 2 use setting 0.

Coverage includes each independently shared shell, release and
subsequent tail identity, idle events, equal-value ticks, defined
signed Int boundaries, retained downstream graphs, dynamic source
rewiring, release printing, escaped callbacks, managed and effectful
fallbacks, ordered shared random effects and retirement with zero
remaining edges. The oracle hash is
`20d40c8296230f846f4ed364b9e90b2687e5696d46d5d3783aa290f595ebb5bb`.

[direct-path.py](direct-path.py) separately observes the new internal
diagnostics under the same active configuration and fixture. It checks
that an event with no eligible replacement cannot publish directly.
All five native sanitizer probes and all five Node Wasm probes pass.
The probes print one extra diagnostic line, then compare the remaining
stdout byte for byte with the historical oracle.

| Scheduler | Direct publications per probe | Refresh skips | Survivor skips |
| --- | ---: | ---: | ---: |
| 0 | 38 | 0 | 0 |
| 1 | 38 | 0 | 0 |
| 2 | 38 | 0 | 0 |
| 3 | 38 | 38 | 38 |
| 4 | 38 | 38 | 38 |

This is evidence for valid generated programs and the measured
configuration, not an arbitrary-program proof. The shared-shell and
generic/effectful fallback paths execute in the fixture. The additional
installed-edge mismatch or unavailable-index branches do not execute
in these active probes. The initial preparation attempt failed before
execution because the extracted merger lacked its re import. The
corrected replay passed.

## Production browser

All six exact production bundles, each paired with the unchanged prior
frontend, pass 344 fresh DOM oracle batches for both JS and Wasm. That
is 4,128 batch checks. The common DOM digest is
`3baa0569db7e1339595e6a41deb8d3f9bf65d74a101d5d77c76e27a6acc6ce31`.
The replay verifies no Wasm request for JS, exactly one Wasm request
for Wasm and the fetched response SHA-256.

| Mode | Fetched production Wasm SHA-256 |
| --- | --- |
| ready-f1-b | `110d37494a65a3983563ed6053e1632892c167deb9e67c700fb1a529626ac513` |
| ready-f1-direct | `7fc9f0e6a0bad151b2f950ea285f97fdaef540513dbff72449f399ce7658cd28` |
| scan-f1-b | `5d90dc160e266f39e0a0abafe65675e38629184ed33fd1691e16f13b4fd498e6` |
| scan-f1-direct | `5237831986138670fde6af84897b224faddac11ceb2252213b14cc2de9171d9d` |
| delta-f1-b | `bf1eb5bccf3e8d56f7cf4b2f438384a26f71598aa227d3f93be5393922a00a1f` |
| delta-f1-direct | `9ad60138357b7f280daf9a75eecfdb55a0870bc75d9903614e6eb874b8a1391e` |

[browser-check.py](browser-check.py) checks the production and counted
Node reports against the registered artifacts, the native fixture
hashes and binary hashes, the frontend identity and the fetched
production Wasm hashes. The exact registered source and dist bundles,
input pin manifests, DOM reports and pinned frontend are in
[archive/browser-evidence.tar.gz](archive/browser-evidence.tar.gz).
All 729 members pass a fresh extraction and SHA-256 check.
The pinned dependency installation stays in scratch; the archive
also records the native and Node verification reports.

## Replay

The following commands use the pinned scratch compiler, prior B
reference, Emscripten and dependency installation.

```bash
source /tmp/rizzo-dense-ui-toolchain.wD5R3d/env.sh
source /tmp/rizzo-web.hFZAnf/emsdk-4.0.10/emsdk_env.sh
S=/tmp/rizzo-stable-dispatch.9KD73z
V=experiments/stable-dispatch-research/verification
E=$(mktemp -d)
python3 "$V/regression.py" --compiler /tmp/rizzo-tail-automatic.MVgMNq/compiler.exe --scratch "$S" --evidence "$E/regression"
python3 "$V/direct-path.py" "$E/regression" "$E/direct-path"
python3 "$V/regression-check.py" "$E/regression" "$E/direct-path"
python3 "$V/browser-check.py" "$S"
```

[browser-prepare.sh](browser-prepare.sh) records browser registration
and verification. It requires the scratch browser directory not to exist.

The subsequent [timing report](../results/timing/README.md) uses this
wrapper. Execute both orders serially only in a confirmed quiet window:

```bash
export CONTINUATION_QUIET_WINDOW=confirmed
"$V/browser-timing.sh" "$S" "$S/browser-direct-forward" forward
"$V/browser-timing.sh" "$S" "$S/browser-direct-reverse" reverse
```

The forward order is ready B/direct, scan B/direct, delta B/direct.
Reverse uses the exact reversed list. The original browser timer
alternates JS/Wasm order by replay. The wrapper checks registered
artifacts and oracle reports first. Its default is 21 warm samples for
each of five scenarios at both 128 and 1,280 rows. No elapsed samples
are part of this verification.
