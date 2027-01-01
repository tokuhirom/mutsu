use Test;

# A module's `BEGIN` or computed constant that reads a variable of the module
# sees it before the module's statements run, also when the module comes from
# the cache: its tree holds the `BEGIN` as written, which runs again. A method
# in a nested block makes the class take another way through the compiler
# (#26028). Each module is loaded by two programs, one after the other.

plan 16;

my $home = $*TMPDIR.add("begin-in-a-module-{$*PID}-{now.to-posix[0].Int}");
mkdir $home;
END {
    sub remove(IO::Path $dir) {
        for $dir.dir { .d ?? remove($_) !! .unlink }
        $dir.rmdir;
    }
    remove($home) if $home.defined && $home.d;
}

my $count = 0;
sub shows(Str $body, Str $program, *@expected) {
    my $dir = $home.add('m' ~ ++$count);
    mkdir $dir;
    $dir.add('BeginAgain.rakumod').spurt:
        "unit module BeginAgain;\nmy \$z = 200;\n$body\nsub f is export \{ \$z }\n";
    my @got = (^2).map: {
        my $run = run $*EXECUTABLE, '-I', $dir.absolute, '-e',
            "use BeginAgain; say f; $program", :out, :err;
        $run.err.slurp(:close);
        $run.out.slurp(:close).lines.List
    };
    is-deeply @got.List, (@expected.List, @expected.List), "$body $program".trim;
}

shows Q«class B is export { constant k = $z.defined; { method y { 1 } } }»,
    Q«say B.y; say B::k»,
    '200', '1', 'False';

shows Q«class B is export { constant k = $z.defined; { my $y = 2; constant q = $y.defined; method y { $y } }; BEGIN { $z } }»,
    Q«say B.y»,
    '200', '2';

shows Q«class B is export { constant k = do { $z = 4; $z.Str.chars }; { method y { $z } } }»,
    Q«say B.y; say B::k»,
    '200', '200', '1';

shows Q«class B is export { has $.a = BEGIN $z.defined; { method y { $z } } }»,
    Q«say B.y; say B.new.a»,
    '200', '200', 'False';

shows Q«class B is export { BEGIN { $z = 7; $z.Str }; { method y { $z } } }»,
    Q«say B.y»,
    '200', '200';

shows Q«my $w; class B is export { BEGIN { $w = $z.^name }; { method y { $w } } }»,
    Q«say B.y»,
    '200', 'Any';

shows Q«class B is export { { constant q = $z.defined; method y { q } } }»,
    Q«say B.y»,
    '200', 'False';

shows Q«class B is export { { my $v; BEGIN { $v = $z.^name }; method y { $v } } }»,
    Q«say B.y»,
    '200', 'Any';

shows Q«grammar G is export { constant k = $z.defined; { method y { k } } }»,
    Q«say G.y»,
    '200', 'False';

shows Q«class B is export { constant k = $z.defined }»,
    Q«say B::k»,
    '200', 'False';

shows Q«class B is export { constant k = do { $z.defined }; say "b"; { our $w = 1 } }»,
    Q«say B::k»,
    'b', '200', 'False';

shows Q«class B is export { my $k = BEGIN $z.defined; say $k; { method y { 1 } } }»,
    Q«»,
    'False', '200';

shows Q«class B is export { constant k = EVAL q[$z.defined]; { method y { 1 } } }»,
    Q«say B::k»,
    '200', 'False';

shows Q«module P is export { constant k = $z.defined }»,
    Q«say P::k»,
    '200', 'False';

shows Q«class B is export { if 1 { constant k = $z.defined; say k } }»,
    Q«»,
    'False', '200';

shows Q«class B is export { my $q = 5; { constant k = $q.defined; say k; say $q } }»,
    Q«»,
    'False', '5', '200';
