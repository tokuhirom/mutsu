use v6;
use Test;

plan 10;

# `CompUnit::Handle.from-unit($stash)` builds a handle over a unit a
# repository made itself, and a user repository on `$*REPO`'s chain that
# answers `need` with a `CompUnit` over such a handle is what `require`
# merges into GLOBAL (#21291).

{
    my $unit := Stash.new;
    my $pkg := Metamodel::PackageHOW.new_type(:name<HandleUnit21291>);
    $unit<HandleUnit21291> := $pkg;
    $unit<&EXPORT> := sub (*@) { %() };
    my $h = CompUnit::Handle.from-unit($unit);
    isa-ok $h, CompUnit::Handle, 'from-unit builds a handle';
    ok $h.globalish-package === $unit, 'its globalish-package is the stash';
    ok $h.unit === $unit, 'its unit is the stash';
    isa-ok $h.export-sub, Callable, 'its export-sub is the stash\'s &EXPORT';
    nok $h.export-package.defined, 'a stash with no EXPORT has no export-package';
    throws-like { CompUnit::Handle.from-unit(42) }, Exception,
        'from-unit takes a Stash';
}

my @asked;

class Mem does CompUnit::Repository {
    method need($spec, |c) {
        return $!next-repo.need($spec, |c) unless $spec.short-name eq 'Virtual21291';
        @asked.push: $spec.short-name;
        my $pkg := Metamodel::PackageHOW.new_type(:name<Virtual21291>);
        $pkg.WHO<&hi> := sub { 'from-unit' };
        my $unit := Stash.new;
        $unit<Virtual21291> := $pkg;
        CompUnit.new(:short-name<Virtual21291>, :handle(CompUnit::Handle.from-unit($unit)),
            :repo(self), :repo-id<mem-virtual>)
    }
    method loaded() { () }
    method id() { 'mem' }
    method path-spec() { 'mem#' }
}

CompUnit::RepositoryRegistry.use-repository(Mem.new);

require Virtual21291;
is Virtual21291::hi(), 'from-unit', 'require merges the unit\'s package into GLOBAL';
is ::('Virtual21291').WHO<&hi>(), 'from-unit', 'the package is found by name';
is @asked.elems, 1, 'the user repository was asked';

lives-ok { require ::('Test') }, 'a module the user repository delegates still loads';
