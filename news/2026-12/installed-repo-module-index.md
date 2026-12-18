# Module lookups in an installed repository use a per-process index

Every `use` that resolved a module against an installed repository (`inst#...`, where `mzef`
installs dists) read and JSON-parsed the metadata file of every installed dist, once in the
parser's import scan and again in the runtime's loader. A program paid O(lookups x installed
dists): with the 55 dists of Anton's application benchmarks installed, `use Math::NIntegrate`
spent about two thirds of its run there (#22601).

The new `mutsu_syntax::installed_repo_index` reads a repository's `dist/*.json` once per process,
deserializing only `provides` and `version`, and maps every provided module name to its
providers. The parser and the runtime both answer from it, so they keep agreeing on which file a
module is, and the runtime re-reads only the metadata of the dists that provide the requested
module (for the `:ver`/`:auth`/`:api` selectors). The index remembers the `dist/` directory's
mtime and is rebuilt when a dist is installed or uninstalled during the run.

`use Math::NIntegrate` went from ~270 ms to ~110 ms; Anton's Geographic-names benchmark from
~0.90 s to ~0.74 s.
