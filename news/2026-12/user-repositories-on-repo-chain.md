# A user-defined `CompUnit::Repository` can join `$*REPO`'s chain

`CompUnit::RepositoryRegistry.use-repository` used to refuse any repository
class other than the built-in FileSystem and Installation ones ("a Masker
cannot join the repository chain"). `CompUnit::Repository::Mask`, which hides
installed modules for testing, needs exactly that: it puts a link at the head
of `$*REPO` that dies for a masked module and delegates every other one.

Following ADR-20604, `use-repository` now accepts any repository, sets its
`next-repo` to the previous head and makes it the head, process-wide. Before
a `use`, `need` or `require` loads a module, the chain is consulted from the
head. A built-in link that holds the module answers natively, and a user link
has its own `need` called. When that `need` delegates with
`self.next-repo.need($spec)`, the built-in link only continues the walk from
its own position, so nothing loads until every link agreed. Then the load
runs as before. As on rakudo, the chain is consulted on every request, even
for a module that is loaded already, and a compile-time `use` consults it
once per statement.

The `CompUnit::Repository` role now gives a composing class rakudo's
`$.next-repo` attribute and its `resolve` and `repo-chain` methods, so
`$*REPO.repo-chain` starts with the user link. `CompUnit::Repository::Mask`'s
own test suite now passes, as it does on rakudo.
