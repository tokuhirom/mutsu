# `CompUnit::Repository::Locally` and `::Installable` are composable roles,
# as in rakudo: a user repository class (CompUnit::Repository::Lib) does both
# and gets Locally's prefix handling and one instance per path (#21780).
use lib 't/lib';
use Test;
use nqp;
use LocallyRepoFixture;
use LocallyConstraintFixture;

plan 20;

class MyRepo does CompUnit::Repository::Installable does CompUnit::Repository::Locally {
    method short-id { 'my' }
    method need(|) { die 'not here' }
    method loaded { () }
    method install(|) { True }
    method can-install { True }
}

my $dir = $*TMPDIR.add('mutsu-locally-' ~ $*PID);
my $abs = $dir.absolute;
my $r = MyRepo.new(prefix => $dir.Str);
is $r.Str, $abs, 'Str is the absolute prefix';
is $r.abspath, $abs, 'abspath is public';
is $r.path-spec, 'my#' ~ $abs, 'path-spec is short-id#prefix, settled by new';
is $r.gist, $r.path-spec, 'gist is the path-spec';
is $r.raku, 'MyRepo.new(prefix => ' ~ $abs.raku ~ ')', 'raku rebuilds it from the prefix';
isa-ok $r.prefix, IO::Path, 'prefix is an IO::Path';
is $r.WHICH, 'MyRepo|' ~ $abs, 'WHICH is the class and path';
ok MyRepo.new(prefix => $dir.Str) === $r, 'one instance per class and path';
ok MyRepo.new(prefix => $dir) === $r, 'an IO::Path prefix names the same instance';
is MyRepo.new(prefix => $dir.Str, abspath => 'elsewhere').abspath, $abs, 'abspath is not built from new';
is $r.id, nqp::sha1($r.path-spec), 'id is the SHA-1 of the path-spec';
does-ok $r, CompUnit::Repository, 'Installable does CompUnit::Repository';
is $r.installed.raku, 'Nil', 'installed returns Nil unless the class gives one';
does-ok $r, CompUnit::Repository::Locally, 'the class does Locally';
is $r.source-file('lib/M.rakumod'), $dir.add('lib/M.rakumod'), 'source-file is under the prefix';

ok $*REPO ~~ CompUnit::Repository::Locally, 'the built-in repository still does Locally here';

# A class composed in a module (with the prelude) passes this compunit's
# type constraints, and the reverse.
sub takes(CompUnit::Repository::Locally $repo) { $repo.path-spec }
is takes(FixtureRepo.new(prefix => $dir.Str)), 'fixture#' ~ $abs, 'a module repo passes a Locally constraint';
ok takes($r) eq $r.path-spec, 'and so does this compunit\'s';

# A compunit without the prelude accepts a class composed with it.
is takes-locally($r), $r.path-spec, 'a constraint in a compunit without the prelude accepts it';
ok builtin-is-locally(), 'the built-in repository does Locally there too';
