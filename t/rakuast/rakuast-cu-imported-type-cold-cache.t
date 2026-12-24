use Test;

# A program's `$*CU` names a type of a used module as a type on the first run
# too, when the modules are parsed and not read from the cache (#23660).

plan 2;

my $dir = $*TMPDIR.add("mutsu-cu-cold-cache-$*PID");
LEAVE { sub gone($d) { .d ?? gone($_) !! .unlink for $d.dir; $d.rmdir }; gone($dir) if $dir.d }
$dir.add('lib').mkdir;
$dir.add('lib/CuColdTypes.rakumod').spurt: q:to/END/;
    unit module CuColdTypes;
    class Tagged is export(:types) { }
    END
$dir.add('main.raku').spurt: qq:to/END/;
    use Test;
    use lib '{$dir.add('lib')}';
    END
$dir.add('main.raku').spurt: :append, q:to/END/;
    use CuColdTypes :types;
    CHECK { say $*CU.statement-list.statements.tail.raku }
    my $a = 1 ~~ Tagged;
    END

for 'empty', 'filled' -> $state {
    # Rakudo has `$*CU` in its RakuAST frontend only.
    my %env = %*ENV, RAKUDO_RAKUAST => 1, XDG_CACHE_HOME => $dir.add('cache').absolute;
    my $proc = run $*EXECUTABLE, $dir.add('main.raku').absolute, :out, :err, :%env;
    my $tree = $proc.out.slurp(:close);
    $proc.err.slurp(:close);
    like $tree, / 'Type::Simple' .* 'Tagged' /, "a type with the cache $state";
}
