use v6;
use Test;

# Worries about Whatever in operators: useless curried assignments, and
# `use fatal` over a `&&` between two of them.

plan 5;

sub warning-of($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

like warning-of('my $x = 1; $x R//= *; 1'), /'Useless use'/, '$x R//= *';
like warning-of('my @a = 1; @a Z= *; 1'), /'Useless use'/, '@a Z= *';
like warning-of('my $x = 1; $x += *; 1'), /'Useless use'/, '$x += *';
lives-ok { EVAL 'my &f = * > 0 && * < 9; 1' }, 'the && worry alone';
dies-ok { EVAL 'use fatal; my &f = * > 0 && * < 9; 1' }, 'an error under use fatal';
