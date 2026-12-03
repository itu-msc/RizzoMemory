# Council review

Independent reviewers evaluated workload and bottleneck attribution,
ownership/order/ABI, correctness evidence, timing and provenance,
and recommendation/history preservation.

| Revision | Astra | Sol | Verdict |
|---|---:|---:|---|
| d020294 | 9.5 | 9.6 | Approve experiment, clarify reporting |
| 53b6eb8 | 9.5 | 9.8 | Refresh edited report checksum |
| ac7693b | 10.0 | 10.0 | Approve, no blockers |

Both reviewers reproduced the count and timing results, verified
the ordinary differential and sanitizer evidence, and supported
retaining both experimental patches without integrating them.
The report corrections did not change any sample. All 24 raw
report and three analysis checksums pass. No new compiled runs
or timings were performed during review. The documented valid
program and full-replay limitations still apply.
