# Pure-list timing results

The ready and scan profiles ran the same 12 pure-list cases on native and Node Wasm in both serial orders, on CPU 4. All 4,032 retained measured samples passed offline checks. The runner also checked three untimed warmups before the 21 measured samples in every process. The raw reports do not retain the warmups.

The final workload was 262,144 first-input nodes per sample, 16 batches of 16,384 nodes each. Length-64 cases used 4,096 transformations per sample and length-1,024 cases used 256. The original 2,097,152-node sample schedule stopped after two case streams because of total wall duration. The coordinator did not discard cases based on performance. Neither partial case stream is included in this report. The final run used the same smaller workload for every mode, target, case and order. See [protocol and preparation](../README.md).

## Evidence checks

The [forward report](lists-forward.json.gz) and [reverse report](lists-reverse.json.gz) contain the exact bytes of the original JSON, compressed with a zero gzip timestamp. The uncompressed SHA-256 values are:

| Report | Bytes | SHA-256 |
|---|---:|---|
| Forward | 680,396 | `dbe00d087b4f95accc09abfff1f97f60a98c93086c8d268c09df1726ac7fb6a9` |
| Reverse | 680,353 | `2fa951032c2b0abad552ec3887797d651bffc3197a0d45aa5e75812653d9e547` |

The [offline checker](analyze.py) recomputes the expected digest for every case, checks all commands, case and mode orders, sample dimensions and all 4,032 measured rows, and recomputes every median, nearest-rank p95 (20th smallest of 21 samples) and ordinal ratio. It checks all 288 prepared verification rows and all 108 file hashes in the prepared archive. Run it from any directory with `python3 path/to/lists/results/analyze.py`. Its output is the [full summary](summary.json), including the minimum, median, p95 and maximum in nanoseconds for each mode and case, and the four matched comparisons. No benchmark runs during this check.

The offline audit also hashed the original scratch binaries and files against the manifest, independently hashed the compiler executable, and compared all 18 pinned runtime and standard-library files with the Git tree at the recorded revision. It used `size` and `objcopy` on the original native binaries to verify the recorded size totals and all eight native section hashes. Each timing report pins the unchanged prepared manifest and verification record and the final timing script. The [evidence checksums](../evidence.sha256) cover the archive, reports and analysis files.

The preparation archive and the original manifest retain the original preparation script SHA-256 `4f2bc6fbe4b4051790485e86cfab7694e581fd87227e579fafe344ae4f5c8e90`. The final timing runner SHA-256 is `7252a44466da9f3e359e54d3fa44b56b7aef624fe3fc5221507a7f7143dec46b`. Its hash differs because of the serial input protocol and the sample-size flag. The compiler executable SHA-256 is unchanged.

## Ready compared with scan

Each cell gives ready median divided by scan median, then ready p95 divided by scan p95. A ratio above 1 means ready took longer. These are ratios of each mode's own distribution statistics, not medians of ordinal sample ratios. The processes ran in separate serial streams, so even the retained ordinal ratios are not paired adjacent measurements. The p95 is one order statistic in a short sample stream, not a confidence bound.

### Native

| Case | Forward base med / p95 | Forward dense med / p95 | Reverse base med / p95 | Reverse dense med / p95 |
|---|---:|---:|---:|---:|
| append-unique-64 | 0.996 / 1.002 | 1.012 / 0.972 | 1.017 / 1.069 | 0.999 / 1.006 |
| append-shared-64 | 0.999 / 1.028 | 0.985 / 0.969 | 1.000 / 1.091 | 0.985 / 1.274 |
| reverse-unique-64 | 1.006 / 1.008 | 1.003 / 0.998 | 1.001 / 1.001 | 1.002 / 1.004 |
| reverse-shared-64 | 0.945 / 0.939 | 0.997 / 0.994 | 1.082 / 1.077 | 1.004 / 1.027 |
| map-int-unique-64 | 1.002 / 1.001 | 0.999 / 0.998 | 0.997 / 1.007 | 0.981 / 0.982 |
| map-int-shared-64 | 1.179 / 1.191 | 1.180 / 1.229 | 1.172 / 1.115 | 1.169 / 1.174 |
| map-unique-64 | 1.009 / 1.009 | 1.008 / 1.008 | 0.998 / 0.999 | 1.002 / 0.980 |
| map-shared-64 | 1.058 / 1.061 | 1.061 / 0.871 | 1.065 / 1.078 | 1.052 / 1.046 |
| append-shared-1024 | 1.009 / 0.996 | 1.005 / 1.082 | 1.014 / 1.007 | 1.014 / 1.021 |
| reverse-unique-1024 | 1.002 / 1.008 | 1.003 / 1.007 | 1.000 / 0.936 | 1.046 / 1.047 |
| map-int-unique-1024 | 0.999 / 1.004 | 0.996 / 0.991 | 0.996 / 1.013 | 1.001 / 0.988 |
| map-shared-1024 | 1.092 / 1.103 | 1.081 / 1.088 | 1.104 / 1.055 | 1.090 / 1.069 |

### Node Wasm

| Case | Forward base med / p95 | Forward dense med / p95 | Reverse base med / p95 | Reverse dense med / p95 |
|---|---:|---:|---:|---:|
| append-unique-64 | 0.970 / 0.985 | 1.006 / 0.981 | 0.962 / 0.828 | 0.989 / 0.834 |
| append-shared-64 | 0.963 / 0.905 | 0.987 / 0.976 | 0.968 / 0.911 | 0.993 / 1.033 |
| reverse-unique-64 | 0.976 / 0.985 | 0.997 / 1.010 | 1.011 / 1.016 | 1.029 / 1.015 |
| reverse-shared-64 | 1.033 / 1.033 | 1.042 / 1.068 | 1.009 / 1.027 | 1.015 / 1.025 |
| map-int-unique-64 | 1.015 / 1.024 | 1.109 / 1.084 | 1.107 / 1.117 | 1.022 / 0.979 |
| map-int-shared-64 | 0.879 / 0.861 | 1.030 / 0.984 | 1.040 / 1.024 | 1.045 / 0.974 |
| map-unique-64 | 1.022 / 1.011 | 1.049 / 1.058 | 1.005 / 1.018 | 0.983 / 0.969 |
| map-shared-64 | 0.987 / 0.954 | 1.024 / 1.014 | 1.040 / 1.000 | 0.994 / 0.967 |
| append-shared-1024 | 1.004 / 0.967 | 0.970 / 0.917 | 0.998 / 1.000 | 0.989 / 0.994 |
| reverse-unique-1024 | 0.995 / 0.972 | 0.989 / 0.996 | 0.978 / 0.963 | 1.004 / 0.989 |
| map-int-unique-1024 | 0.993 / 0.983 | 0.985 / 0.963 | 1.011 / 0.585 | 1.023 / 0.999 |
| map-shared-1024 | 1.030 / 1.032 | 1.013 / 1.013 | 1.004 / 1.022 | 0.979 / 0.984 |

Native unique reverse and unique integer map mostly show small median differences. The larger repeated contrasts favor scan on shared integer map at length 64 (ready medians 16.9% to 18.0% longer and p95s 11.5% to 22.9% longer) and shared managed string map at length 1,024 (medians 8.1% to 10.4% longer and p95s 5.5% to 10.3% longer). Shared managed string map at length 64 also has ready medians 5.2% to 6.5% longer, but the forward dense p95 favors ready because the scan-dense tail is longer. Base shared reverse at length 64 changes direction between orders.

Node Wasm has mixed directions and smaller repeated differences. Shared reverse at length 64 takes longer with ready in all four median and p95 comparisons. Shared append at length 64 has lower ready medians in both orders, but the reverse dense p95 is higher. Shared integer map at length 64 illustrates order sensitivity. Base ready/scan median is 0.879 forward and 1.040 reverse; the forward scan dense/base negative control is 0.865. Unique integer map at length 64 has an order-sensitive base/dense contrast of similar size to the scheduler contrast. The reverse base unique integer map at length 1,024 has ready/scan p95 0.585, but its scan dense/base p95 is 0.596. Do not interpret those tails as scheduler improvements.

## Negative controls

The generated C is byte-identical across all four profiles. Within each scheduler, base and dense have identical native machine instructions in `.text` and byte-identical Wasm module and JS glue. Native complete ELF files are not byte-identical because embedded assertion paths differ; the recorded `.rodata` hashes preserve that distinction. There is no executed continuation optimization in these cases. Base/dense contrasts are negative measurement controls, not evidence of optimization benefits.

The table gives the observed range of dense/base ratios over the 12 cases for each target and order, separately for each scheduler. It describes dispersion of the controls, not a statistical error bound.

| Target, order | Scan median | Scan p95 | Ready median | Ready p95 |
|---|---:|---:|---:|---:|
| Native, forward | 0.987 to 1.007 | 0.960 to 1.211 | 0.975 to 1.063 | 0.963 to 1.072 |
| Native, reverse | 0.989 to 1.022 | 0.927 to 1.212 | 0.939 to 1.043 | 0.939 to 1.416 |
| Node Wasm, forward | 0.865 to 1.023 | 0.890 to 1.034 | 0.982 to 1.094 | 0.932 to 1.050 |
| Node Wasm, reverse | 0.965 to 1.026 | 0.596 to 1.048 | 0.921 to 1.023 | 0.906 to 1.048 |

For example, the reverse native ready dense/base p95 for shared append at length 64 is 1.416 even though the machine instructions match. In forward Node Wasm the byte-identical scan comparison on shared integer map at length 64 has medians of 4.988 and 5.766 ms for dense and base. This noise precludes an elapsed ranking from similar small or order-sensitive contrasts.

## Code size, memory and interpretation

The [prepared size and allocation table](../README.md#prepared-verification-and-measurements) remains valid. All 96 counted records have identical allocation counts and requested-byte measurements across the four modes within each case and target. Every counted record has zero scheduler statistics, zero final live requested bytes and equal allocation and release counts. The maximum setup and transformation live byte measures refer to one 16,384-node batch; they are not process RSS. The final timing samples repeat that batch and release its owners before building the next batch. All measured Node sample records have the same initial and final linear-memory capacity of 17,891,328 bytes. They show no capacity growth. Native reports zero for both Wasm capacity fields.

Ready increases the linked native file by 5,200 bytes (6.79%), the native `size` text total by 5,495 bytes (9.47%) and the Wasm module by 4,076 bytes (14.47%). Node glue remains 56,304 bytes. These are sizes of the complete linked historical fixture, including unused functions. They establish a static cost for these exact binaries, not a general program size prediction.

The driver never initializes or executes the scheduler. Every measured record has zero heap signals and heap epoch. The untimed counted checks confirm zero scheduler activity. No ready/scan elapsed ratio here measures scanning or scheduling savings. The repeated native shared-map contrasts are observations of complete compiled artifacts, not proof of a causal scheduler runtime penalty. Different linked code and code layout are secondary effects; the experiment does not isolate them from timing noise. The pure controls do not justify a universal elapsed ranking, and they provide no evidence for changing the scheduler recommendation on the basis of pure-list timing alone. They do establish the linked code-size cost and no observed requested-memory difference in this fixture.
