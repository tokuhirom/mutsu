use v6;
use Test;

plan 7;

# A user repository on `$*REPO`'s chain that answers `need` with a unit it
# loads from its own storage -- a FileSystem repository over a directory that
# is not on the chain -- is what the request imports from (#21211).

my $store = $*TMPDIR.add("mutsu-21211-{$*PID}");
BEGIN {
    my $dir = $*TMPDIR.add("mutsu-21211-{$*PID}");
    $dir.mkdir;
    $dir.add('Virtual21211.rakumod').spurt:
        "unit module Virtual21211; our sub hi is export \{ 'virtual' \}";
    $dir.add('Static21211.rakumod').spurt:
        "unit module Static21211; our sub st is export \{ 'static' \}";
}
END { try { .unlink for $store.dir; $store.rmdir } }

my @built;

class Mem does CompUnit::Repository {
    has $.store;
    method need($spec, |c) {
        return $!next-repo.need($spec, |c)
            unless $spec.short-name eq any('Virtual21211', 'Static21211');
        my $cu = CompUnit::Repository::FileSystem.new(:prefix($!store)).need($spec);
        @built.push: $cu.short-name;
        $cu
    }
    method loaded() { () }
    method id() { 'mem' }
    method path-spec() { 'mem#' }
}

BEGIN CompUnit::RepositoryRegistry.use-repository(
    Mem.new(:store($*TMPDIR.add("mutsu-21211-{$*PID}").absolute)));

use Static21211;
is st(), 'static', 'a compile-time use imports from the unit the user repository loaded';

require Virtual21211 <&hi>;
is hi(), 'virtual', 'require imports from the unit the user repository loaded';
is Virtual21211::hi(), 'virtual', 'the unit\'s package is reachable';
is @built.grep('Virtual21211').elems, 1, 'the user repository built the unit';

require Virtual21211;
is @built.grep('Virtual21211').elems, 2, 'a later require asks the user repository again';

lives-ok { require ::('Test') }, 'a module the user repository delegates still loads';

try require ::('Nope::Never21211');
isa-ok $!, X::CompUnit::UnsatisfiedDependency,
    'a module nothing on the chain holds is not found';
