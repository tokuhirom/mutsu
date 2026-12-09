# `CompUnit::RepositoryRegistry.use-repository`

`CompUnit::RepositoryRegistry.use-repository($repo)` puts a repository at the
head of `$*REPO`'s chain and returns it, which is what `use lib` does with a
path. mutsu did not have the method. FindBin::libs calls it from its
`sub EXPORT` for each `lib` directory it finds above the program, so loading
the module failed. ProcStats, which uses FindBin::libs, failed with it.

The method now adds a `FileSystem` repository by its directory and an
`Installation` one by its `inst#` spec. A repository the method adds while a
module loads at parse time stays in the chain after the load ends. A `use lib`
inside the module is undone at that point, because it is lexical to the
module. FindBin::libs (4 files) and ProcStats (3 files) now match rakudo,
together with the `is export(...)` tag-constant fix. A user-defined repository
class is refused for now: mutsu's chain holds paths, not repository objects.
