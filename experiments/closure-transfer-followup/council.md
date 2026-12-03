# Council review

Independent reviewers assessed the default regression diagnosis,
ownership classification and ABI, factor counts and ordinary
correctness, serial timing and provenance, and the final
recommendation.

| Revision | Astra | Sol | Verdict |
|---|---:|---:|---|
| 2ef2785 | 9.5 | 9.8 | Approve, no material blockers |

Both confirmed the count predictions, the persistent default
managed-list regression, the 224 passing native/Wasm executions
and all 1,584 paired ratios. The evidence does not establish a
material incremental benefit for the narrower variants.

The replay requires the original pinned compiler binary hash.
Fresh C executable builds with that compiler are supported;
a compiler rebuild with different binary bytes is not supported
by the current runners. Host background load was not recorded
independently during serial timing. Both limitations constrain
reproduction and timing interpretation, not the retained results.

Keep the candidate at `7f8980f` unchanged. The review did not
run new compiled workloads or change remotes.
