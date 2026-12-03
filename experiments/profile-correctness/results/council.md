# Council review

The independent Sol and Astra reviews used five equally weighted criteria:
representative programs and independent oracles, configuration and target
coverage, resource accounting and ownership, reproduction and provenance,
and findings and limitations.

| Revision | Sol | Astra | Verdict |
|---|---:|---:|---|
| c71f62f | 9.2 | 9.0 | Fix fresh archive replay and matrix completeness |
| 5af39ea | 9.7 | 9.5 | Approve, no material blockers |

The reviewers checked the 272 rows, 544 execution records, 1,088 resource
snapshots, source manifests and native entrypoint evidence independently.
Both confirmed the shared manifest validator and complete-matrix checks.
The follow-up replay uses the existing compiler binaries with the rebuild
manifest format. A fresh compiler rebuild and full replay were not part
of this follow-up. The scoped correctness conclusion is unchanged.

The product source and original candidate branch at 7f8980f remain
unchanged. No remote changes were made.
