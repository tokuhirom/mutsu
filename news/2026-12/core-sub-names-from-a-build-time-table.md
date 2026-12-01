# "Is this a core sub?" is answered from a build-time table

Every `sub` a program declares asks whether Rakudo declares a core sub of the
same name (`is_core_sub_name`, for the main unit's routine registry). The
answer came from a hash set built on the first call by line-scanning the sub
rows of the `rakudo_candidates.txt` snapshot, about 1.7M instructions once
per process. That is a third of the whole run of `sub f() { 1 }; say f()`,
and 4% of `bench-threads-serial`.

The 419 names now live in a generated table (`rakudo_core_sub_names.rs`):
one packed string and its end offsets, sorted, so no relocation per entry,
answered by a binary search. A unit test regenerates the table from the
snapshot and fails when the committed one is stale.

The qualified-name helpers `has_separator` and `last_separator`, which the
parser asks about many names, also stop building a substring searcher per
call for `::`, `<` and `«`. They now scan bytes, pinned to the searches they
replace by a unit test.

| script | before | after |
|---|---:|---:|
| `sub f() { 1 }; say f()` | 5.04M Ir | 3.37M Ir |
| `bench-threads-serial` (one workload) | 39.41M Ir | 37.37M Ir |
