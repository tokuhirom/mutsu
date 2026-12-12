# The scheduled ecosystem sweep records results again

From 2026-12-06 every scheduled run of `ecosystem-sweep.yml` failed. Every shard died at its
first distribution with `TypeError: expected str, bytes or os.PathLike object, not NoneType`,
so the canonical ledger kept its 12-06 records. Fixes merged after that date, such as the
`ake` multi-family fix (#20436), never showed up in it.

The cause was the REA-only sweep's `--output-dir` option. `record_path` read it as
`getattr(args, "output_dir", DISTS_DIR)`. argparse always defines the attribute, with a default
of `None`, so that `getattr` default never applied. A canonical run therefore joined its record
path onto `None`. `record_path` now falls back on the canonical record directory when the option
is unset, so a canonical run writes under `ecosystem/dists/` again. A `--rea-only` run still
writes under its `--output-dir`.
