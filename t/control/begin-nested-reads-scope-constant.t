use Test;

# A nested `BEGIN` reads a literal term constant its scope declared ahead of
# it, as rakudo does: the declaration fixed the value at parse time (#20758).
# It used to stay in the prologue, whose run saw the bareword instead.

plan 6;

sub run-code(Str $code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close).lines.join(',')
}

is run-code('{ my constant b = 7; BEGIN say b }'), '7', 'in a bare block';
is run-code('sub f { my constant b = 7; BEGIN say b }'), '7', 'in a routine';
is run-code('{ constant b = 7; BEGIN say b }'), '7', 'an our-scoped one';
is run-code('{ my constant b = 7; { BEGIN say b + 1 } }'), '8', 'from an inner block';
is run-code('{ my constant b = 7; BEGIN say b; say b }'), '7,7',
    'the constant still holds its value at run time';
is run-code('my constant b = 1; { my constant b = 7; BEGIN say b }; BEGIN say b'), '7,1',
    'the innermost declaration wins';
