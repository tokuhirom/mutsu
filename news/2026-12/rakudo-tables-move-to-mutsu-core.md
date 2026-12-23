# The tables of Rakudo's built-in routines live in `mutsu-core`

The packaged `mutsu` crate reached the 9 MiB `make check-package-size` allows, so
every pull request that added a little code failed CI. The five generated tables of what
Rakudo declares (routine candidates, method tables, method signatures, exception
attributes) moved from `src/` to `crates/mutsu-core/src/rakudo_data/`, as ADR-22524 D7/D8
plan for that case. They are 0.3 MiB of the archive. The limit is unchanged, and so is
what the interpreter does.
