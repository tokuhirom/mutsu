use Test;

# What a backtrace calls the frames other than plain subs and blocks (#23911).

plan 8;

# The lines of the backtrace of a program that dies, up to the mainline.
sub lines-of(Str $code) {
    my $p = run $*EXECUTABLE, '-e', $code, :out, :err;
    $p.out.slurp(:close);
    $p.err.slurp(:close).lines.grep(/^ \s+ 'in ' /).map(*.trim).join("\n")
}

is lines-of('my $m = method { die "b" }; 5.$m'),
    "in method  at -e line 1\nin block <unit> at -e line 1", 'an anonymous method value';
is lines-of('my $m = method foo { die "b" }; 5.$m'),
    "in method foo at -e line 1\nin block <unit> at -e line 1", 'a named method value';
is lines-of('my $s = sub { die "b" }; $s()'),
    "in sub  at -e line 1\nin block <unit> at -e line 1", 'an anonymous sub';
is lines-of('grammar G { regex TOP { a { die "x" } } }; G.parse("a")').lines.grep(/regex/).elems, 1,
    'a regex is called a regex';

# `.result` is reported where it was called, the cause where it died.
is lines-of("my \$p = start \{ die 'x' \};\n\n\$p.result"),
    "in block <unit> at -e line 3\nin block  at -e line 1", '.result of a broken Promise';
{
    my $p = Promise.broken('x');
    try $p.result;
    isa-ok $!.result-backtrace, Backtrace, '.result-backtrace';
}
is lines-of("my \$p = start \{ die 'x' \};\n\nawait \$p"),
    "in block <unit> at -e line 3\nin block  at -e line 1", 'await of a broken Promise';

is lines-of('EVAL q[die "x"]').lines.tail, 'in block <unit> at -e line 1',
    'EVAL ends with the line of its caller';
