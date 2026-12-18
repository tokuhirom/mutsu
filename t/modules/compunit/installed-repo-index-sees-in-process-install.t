use v6;
use Test;

# Module lookups in an installed repository answer from a per-process index
# of its dist metadata (#22601). The index must notice a dist installed later
# in the same process, and a lookup that missed before the install must not
# stay cached as a miss.
plan 5;

constant PREFIX = $*TMPDIR.add('idx-repo-' ~ $*PID);
use lib "inst#{PREFIX.absolute}";

my $src = $*TMPDIR.add('idx-src-' ~ $*PID);
END { run 'rm', '-rf', ~$src, ~PREFIX if $src.e || PREFIX.e }
PREFIX.mkdir;

sub make-dist(Str $name, Str $value) {
    my $dir = $src.add($name);
    $dir.add('lib').mkdir;
    $dir.add("lib/$name.rakumod").spurt:
        "unit module $name;\nour sub value() is export \{ '$value' \}\n";
    $dir.add('META6.json').spurt:
        qq/\{"name":"$name","ver":"1","auth":"zef:test","provides":\{"$name":"lib\/$name.rakumod"\}\}/;
    $dir
}

my $repo = CompUnit::Repository::Installation.new(:prefix(PREFIX));

nok (try require ::('IdxFirst')), 'not installed yet: the lookup misses';

$repo.install(Distribution::Path.new(make-dist('IdxFirst', 'first')));
ok (try require ::('IdxFirst')) !=== Nil, 'installed in this process: found after an earlier miss';
is ::('&IdxFirst::value')(), 'first', 'the installed source is the one loaded';

$repo.install(Distribution::Path.new(make-dist('IdxSecond', 'second')));
ok (try require ::('IdxSecond')) !=== Nil, 'a second install is seen too';
is ::('&IdxSecond::value')(), 'second', 'and loads its own source';
