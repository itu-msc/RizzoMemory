# Council review

The independent reviewers assessed local branch history and
supersession, the selected ownership optimization and ABI,
historical and candidate counts and ordinary correctness, serial
timing and replay, and preservation of scope.

| Revision | Astra | Sol | Verdict |
|---|---:|---:|---|
| 714817a | 9.5 | 9.4 | Approve experiment; improve replay preservation |
| f9ad3bb | 10.0 | 9.8 | Approve, no material blockers |

Both reviews confirmed the exact count savings, recorded sanitizer and
Wasm passes, timing ratios and default dense-list regression. Both
confirmed that the follow-up prevents overwriting archived evidence,
which remains byte-identical. The new output arguments were checked
for refusal of existing paths. A full fresh replay and new timing
metadata were not executed in the follow-up.

Retain the isolated experiment. Do not change the recommended candidate
or merge the historical branches.
