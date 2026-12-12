use v6;
use Test;

plan 7;

# `%?RESOURCES` follows the repository that loaded the unit (#20658), as on
# rakudo. The fixture's `META6.json` declares `here` (shipped) and `nope` (not
# shipped); `resources/undecl` is shipped but undeclared.
#
# - `-I <dist>`: the repository's own `META6.json` is the manifest, so a
#   declared resource has a path whether or not the file exists, and an
#   undeclared one has none.
# - `-I <dist>/lib`: no `META6.json` at the prefix; the distribution is
#   synthesized from it, its resources are the files under `../resources`,
#   and the `META6.json` one level up is never read.

my $exe  = $*EXECUTABLE.absolute;
my $dist = $*PROGRAM.parent(3).add('fixtures/res-repo-prefix').absolute;

sub probe(Str $repo) {
    my $code = 'use ResRepoPrefix; say <here nope undecl>.map({ probe($_) }).join(" ")';
    my $r = run($exe, '-I', $repo, '-e', $code, :out, :err, :cwd($dist));
    my $out = $r.out.slurp(:close).trim;
    my $err = $r.err.slurp(:close).trim;
    $r.exitcode == 0 ?? $out.words !! "[exit {$r.exitcode}] $err"
}

my @root = probe($dist);
is @root[0], 'path:here',  '-I dist: a declared, shipped resource has a path';
is @root[1], 'path:nope',  '-I dist: a declared resource has a path even when missing';
is @root[2], 'empty',      '-I dist: an undeclared resource has none';

my @lib = probe("$dist/lib");
is @lib[0], 'path:here',   '-I dist/lib: a shipped resource has a path';
is @lib[1], 'empty',       '-I dist/lib: the META6.json above the prefix is not read';
is @lib[2], 'path:undecl', '-I dist/lib: every shipped file is a resource';

my $r = run($exe, '-e', 'say %?RESOURCES.raku', :out, :err, :cwd($dist));
is $r.out.slurp(:close).trim, 'Nil', '%?RESOURCES in -e code is Nil, even beside a META6.json';
