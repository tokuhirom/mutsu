# mutsu is checked against RakuLaws

`scripts/rakulaws.py` runs [RakuLaws](https://github.com/ash/RakuLaws), a suite of about 13,000 Raku
laws outside roast, on mutsu and on Rakudo with one pinned commit and seed, compares the two runs law
by law, and checks a run against `ci/rakulaws-known-failures.txt`. The first run found 886 laws that
only mutsu breaks and 21 law files that stop early; each is listed with the issue of its cause. See
[docs/rakulaws.md](../../docs/rakulaws.md) (#23483).
