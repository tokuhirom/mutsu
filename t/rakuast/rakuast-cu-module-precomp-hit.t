use Test;

# A module's precompilation entry carries the source-syntax tree its compile
# retained, so a later load that hits the entry builds the module's `$*CU`
# from that tree instead of parsing the source again (#17558 plan B.5). The
# source alone does not parse: the operator the module uses is one an
# imported module's `sub EXPORT` computed the name of, which only the
# module's own parse saw. A re-parse lost `$*CU` ("Dynamic variable $*CU not
# found") on every warm load.
#
# rakudo does not run a precompiled module's CHECK phaser again at all (#21345); mutsu
# still does, so the warm load is where the tree must come from the entry.
plan 6;

my $dir = $*TMPDIR.add("cu-precomp-hit-{$*PID}-{now.Int}");
my $lib = $dir.add('lib');
$lib.mkdir;
$lib.add('CuHitComputedOp.rakumod').spurt(q:to/END/);
sub EXPORT {
    my $name = 'z' ~ 'z';
    Map.new: ("&infix:<$name>" => sub ($a, $b) { $a ~ '+' ~ $b })
}
END
$lib.add('CuHitUser.rakumod').spurt(q:to/END/);
unit module CuHitUser;
use CuHitComputedOp;
CHECK { note "statements: ", $*CU.statement-list.statements.elems }
our sub joined is export { 1 zz 2 }
END

# Our own cache directory, so the first load really is cold.
my $cache = $dir.add('cache');
$cache.mkdir;

sub load() {
    my $proc = run $*EXECUTABLE, "-I$lib", '-e', 'use CuHitUser; print joined',
        :out, :err, :env(%*ENV, XDG_CACHE_HOME => $cache.Str);
    ($proc.out.slurp(:close), $proc.err.slurp(:close))
}

my ($out, $err) = load();
is $out, '1+2', 'the cold load runs the module';
is $err, "statements: 1\n", 'its CHECK reads $*CU';
ok $cache.dir.elems, 'the cold load wrote a cache entry';

($out, $err) = load();
is $out, '1+2', 'the warm load runs the module';
is $err, "statements: 1\n", 'its CHECK reads $*CU built from the cached tree';

($out, $err) = load();
is $err, "statements: 1\n", 'and so does every later warm load';

sub remove-tree(IO::Path $path) {
    remove-tree($_) for $path.d ?? $path.dir !! ();
    $path.d ?? $path.rmdir !! $path.unlink;
}
END { remove-tree($dir) if $dir.e }
