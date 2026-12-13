# `CompUnit::Repository::Locally` and `::Installable` are composable roles,
# as in rakudo: a user repository class (CompUnit::Repository::Lib) does both
# and gets Locally's prefix handling and one instance per path (#21780).
use Test;

plan 10;

class MyRepo does CompUnit::Repository::Installable does CompUnit::Repository::Locally {
    method short-id { 'my' }
    method need(|) { die 'not here' }
    method loaded { () }
    method install(|) { True }
    method can-install { True }
}

my $dir = $*TMPDIR.add('mutsu-locally-' ~ $*PID);
my $r = MyRepo.new(prefix => $dir.Str);
is $r.Str, $dir.absolute, 'Str is the absolute prefix';
is $r.path-spec, 'my#' ~ $dir.absolute, 'path-spec is short-id#prefix';
is $r.gist, $r.path-spec, 'gist is the path-spec';
is $r.raku, 'MyRepo.new(prefix => ' ~ $dir.absolute.raku ~ ')', 'raku rebuilds it from the prefix';
isa-ok $r.prefix, IO::Path, 'prefix is an IO::Path';
ok MyRepo.new(prefix => $dir.Str) === $r, 'one instance per class and path';
does-ok $r, CompUnit::Repository, 'Installable does CompUnit::Repository';
does-ok $r, CompUnit::Repository::Locally, 'the class does Locally';
is $r.source-file('lib/M.rakumod'), $dir.add('lib/M.rakumod'), 'source-file is under the prefix';

class OnlyLocal does CompUnit::Repository does CompUnit::Repository::Locally {
    method short-id { 'only' }
    method id { 'only-id' }
    method need(|) { die 'not here' }
    method loaded { () }
}
is OnlyLocal.new(prefix => $dir.Str).id, 'only-id', 'a class method overrides the role';
