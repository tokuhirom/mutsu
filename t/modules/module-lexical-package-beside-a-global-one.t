use v6;
use Test;

# `V::f` in a module with a `my module V` is that module's, and the program's
# `V` everywhere else, whichever is called first (#24567).

my @programs =
    'module V { our sub f { "p" } }; say mx(), " ", V::f(); say mx(), " ", V::f()'
        => "m99 p\nm99 p\n",
    'module V { our sub f { "p" } }; say V::f(), " ", mx()' => "p m99\n",
    'module V { our $v = 1; our sub f { "m" ~ $v } }; say mx(), " ", V::f(), " ", $V::v'
        => "m99 m1 1\n",
    'module V { our $v = 1; our sub f { "p" } }; say my-ref(), " ", &V::f(); $V::v = 3; say mx(), $V::v'
        => "m9 p\nm993\n";

plan +@programs;

my $lib = $*TMPDIR.add("mutsu-module-lexical-package-$*PID-{(1e9 * rand).Int}");
$lib.mkdir;
my $file = $lib.add('LexicalV.rakumod');
LEAVE {
    # rakudo leaves a `.precomp` directory beside the module.
    sub remove(IO::Path $path) {
        if $path.d { remove($_) for $path.dir; $path.rmdir } else { $path.unlink }
    }
    remove($lib);
}
$file.spurt: q:to/END/;
    my module V { our $v = 9; our sub f { "m" ~ $v } }
    sub mx is export { V::f() ~ $V::v }
    sub my-ref is export { &V::f() }
    END

for @programs -> (:key($program), :value($expected)) {
    my $proc = run $*EXECUTABLE, '-I', $lib.absolute, '-e', "use LexicalV; $program", :out, :err;
    is $proc.out.slurp(:close), $expected, $program;
    $proc.err.slurp(:close);
}
