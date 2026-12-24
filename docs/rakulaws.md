# Checking mutsu against RakuLaws

[RakuLaws](https://github.com/ash/RakuLaws) is a test suite outside roast: about 13,000 statements
("laws") about Raku, each tried on generated values. One seed gives the same values on every
implementation, so a run on mutsu can be compared with a run on Rakudo law by law.

`scripts/rakulaws.py` pins the suite's commit and the seed and fetches the suite into
`tmp/rakulaws/suite` on first use.

```bash
scripts/rakulaws.py run --out tmp/rakulaws/mutsu                 # target/release/mutsu, ~12 min on 4 cores
scripts/rakulaws.py run --out tmp/rakulaws/mutsu S32-num S05-mass/rx   # only these; replaces their output
scripts/rakulaws.py check --ours tmp/rakulaws/mutsu              # against the known failures
scripts/rakulaws.py run --engine raku --out tmp/rakulaws/raku
scripts/rakulaws.py report --ours tmp/rakulaws/mutsu --reference tmp/rakulaws/raku
```

`ci/rakulaws-known-failures.txt` lists every law that mutsu breaks, with the issue of its cause, or
`both` when Rakudo breaks it too. `check` exits 1 when a law that is not listed breaks and when a
listed one holds.

- **Fixing an issue that is named in the list:** run its law files, then drop the lines that hold with
  `scripts/rakulaws.py check --ours tmp/rakulaws/mutsu --reference tmp/rakulaws/raku --update`.
  Files the run did not cover keep their lines. The laws are grouped by file, so a law that still
  breaks after the fix may have another cause; move it to that issue.
- **A newly broken law:** compare with the reference before calling it a mutsu bug. Rakudo breaks
  some laws itself.
- A law file that never ends on mutsu is stopped by a time limit and by a limit on its resident
  memory, and its laws without a result count as failing.

## First run (2026-12-24)

RakuLaws `0cfde2e8`, seed 20261219, mutsu `post-v2.0` b9d41b1e, Rakudo 2026.11:

| | laws |
|---|---:|
| Rakudo: tried / broken | 12,993 / 585 |
| broken only by mutsu | 886 |
| held by Rakudo, no result on mutsu (21 files stop early) | 419 |
| broken by both | 290 |
| broken only by Rakudo | 295 |

A second mutsu run gave the same result for every law.

The same day, after the first fixes (`post-v2.0` a0cefc39 plus #23569): 823 broken only by mutsu, 287
without a result (17 files stop early), 294 broken by both. 200 laws of the list hold again.
