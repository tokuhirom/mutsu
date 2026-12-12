# `CompUnit::Handle.from-unit` and `require` of a unit a repository built

`CompUnit::Handle.from-unit($stash)` now exists. It builds a handle whose unit is the stash
itself, as rakudo's does: `.unit` and `.globalish-package` answer the stash, `.export-sub` answers
its `&EXPORT`, and `.export-package` / `.export-how-package` answer the `.WHO` of its `EXPORT` /
`EXPORTHOW` packages.

A user `CompUnit::Repository` on `$*REPO`'s chain can answer `need` with a `CompUnit` over such a
handle, a unit it built without any file. `require` merges the unit's `GLOBALish` contributions,
the whole stash, into `GLOBAL`, as rakudo's `require` merges `$handle.globalish-package`, and the
module counts as loaded (#21291):

```raku
class Mem does CompUnit::Repository {
    method need($spec, |c) {
        return $!next-repo.need($spec, |c) unless $spec.short-name eq 'Virtual';
        my $pkg := Metamodel::PackageHOW.new_type(:name<Virtual>);
        $pkg.WHO<&hi> := sub { 'from-unit' };
        my $unit := Stash.new; $unit<Virtual> := $pkg;
        CompUnit.new(:short-name<Virtual>, :handle(CompUnit::Handle.from-unit($unit)),
            :repo(self), :repo-id<mem-virtual>)
    }
    method loaded() { () };  method id() { 'mem' }; method path-spec() { 'mem#' }
}
CompUnit::RepositoryRegistry.use-repository(Mem.new);
require Virtual;
say Virtual::hi();   # from-unit
```

The package half of `Stash.BIND-KEY` became `Interpreter::bind_package_stash_entry`, so the merge
binds each entry exactly as `GLOBAL::<Name> := ...` does. A `Stash.new` keeps its entries in its
hash storage rather than in the `symbols` a package stash materializes, and
`Interpreter::stash_entries` reads both.

Importing from such a unit (a `use`, or a `require` with an import list) and a `CompUnit` an
off-chain Installation answers are still open on #21291.
