use v6;
use Test;

plan 2;

# A user repository on `$*REPO`'s chain may answer `need` with the `CompUnit`
# an off-chain `CompUnit::Repository::Installation` loaded. The request then
# imports from it like any other unit (#21291).

my $root = $*TMPDIR.add("mutsu-inst-answer-{$*PID}");
my $dist-dir = $root.add('dist');
$dist-dir.add('lib').mkdir;
$dist-dir.add('lib/OffChain21291.rakumod').spurt: q:to/MOD/;
    unit module OffChain21291;
    class OffChain21291::Thing { method v { 'thing' } }
    sub hi is export { 'from-installation' }
    MOD
$dist-dir.add('META6.json').spurt:
    '{"name":"OffChain21291","version":"0.1","auth":"test",'
    ~ '"provides":{"OffChain21291":"lib/OffChain21291.rakumod"}}';

my $inst = CompUnit::Repository::Installation.new(:prefix($root.add('inst').absolute));
$inst.install(Distribution::Path.new($dist-dir));

class Mem does CompUnit::Repository {
    method need($spec, |c) {
        return $!next-repo.need($spec, |c) unless $spec.short-name eq 'OffChain21291';
        $inst.need($spec, |c)
    }
    method loaded() { () }
    method id() { 'mem' }
    method path-spec() { 'mem#' }
}

CompUnit::RepositoryRegistry.use-repository(Mem.new);

require OffChain21291 <&hi>;
is hi(), 'from-installation', 'a listed routine is imported from the installed unit';
is ::('OffChain21291::Thing').v, 'thing', 'the unit\'s types are visible by name after the require';

END {
    sub rmtree(IO::Path $d) {
        for $d.dir -> $e { $e.d ?? rmtree($e) !! $e.unlink }
        $d.rmdir;
    }
    try rmtree($root) if $root.e;
}
