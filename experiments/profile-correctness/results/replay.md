# Council follow-up replay

The review of `c71f62f` found that the real-entrypoint runner expected
the original archive manifest instead of the documented rebuild format.
The shared validator now accepts both formats, verifies the archive
binary hash and compares complete source hashes with the pinned
reference manifest. The summary verifier now requires all 272 rows.

The replay used a temporary root with symlinks to the unchanged pinned
archives and a manifest in the documented rebuild format.

```sh
root=/tmp/rizzo-profile-correctness-replay.iXsoA2
python3 experiments/profile-correctness/run.py \
  --archives "$root/pins" --work "$root/native-work" \
  --output "$root/native.json" \
  --case pure-int --variant lean-ready --target native
python3 experiments/profile-correctness/entrypoint/run.py \
  --archives "$root/pins" --work "$root/entrypoint-work" \
  --output "$root/entrypoint.json"
python3 experiments/profile-correctness/summarize.py
python3 experiments/profile-correctness/summarize.py "$root/missing-sanitizers.json.gz"
```

The plain and counted native case passed, and all nine native entrypoint
configurations passed with exact stdout and empty stderr. The full
historical evidence reproduced `summary.txt` byte for byte. The last
command rejected a temporary copy of the evidence with all sanitizer
rows removed. The original 272-row record remains unchanged.
The replay did not rebuild compilers or rerun the full matrix.

The compressed replay records and manifest are in this directory.
```text
04bf9b4cd384dac7ed76203d4c37b7e88d0d5d8f4d57407f10945a43c3721d96  replay-entrypoint.json.gz
50fa01fc440b97ed91a8971adb939877b42380d3b4acd3f90cfa83d1c1739616  replay-manifest.json.gz
4e5c8eb2b8b97d8f71a77253f6af310d74d10b8d74c8b9b3e57f8eaa2619c8ec  replay-native.json.gz
c3dc8013a88e41b47cf66c9074af2194ba994b4026ce99a58f10efe3d901809c  replay-missing-sanitizers.stderr
```
