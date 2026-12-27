use v6;
use Test;

# Worries about Whatever in operators: useless curried assignments, and
# `use fatal` over a `&&` between two of them.

plan 11;

sub warning-of($code) {
    my $proc = run $*EXECUTABLE, '-e', $code, :out, :err;
    $proc.out.slurp(:close);
    $proc.err.slurp(:close)
}

# The worry has to name the assignment: a trailing constant would give one of
# its own.
like warning-of('my $x = 1; $x R//= *; my $y'), /'Useless use of $x R//= *'/, '$x R//= *';
like warning-of('my @a = 1; @a Z= *; my $y'), /'Useless use of @a Z= *'/, '@a Z= *';
like warning-of('my $x = 1; $x += *; my $y'), /'Useless use of $x += *'/, '$x += *';
like warning-of('my $x = 1; $x max= *; my $y'), /'Useless use of $x max= *'/, '$x max= *';
unlike warning-of('my $x = 1; $x += 2; my $y'), /'Useless use'/, '$x += 2 has none';
unlike warning-of('my $x = 1; $x = *; my $y'), /'Useless use'/, '$x = * has none';
lives-ok { EVAL 'my &f = * > 0 && * < 9; 1' }, 'the && worry alone';
dies-ok { EVAL 'use fatal; my &f = * > 0 && * < 9; 1' }, 'an error under use fatal';
{
    EVAL 'use fatal; (*.succ || 1)';
    CATCH { default {
        isa-ok $_, X::Whatever::ShortCircuit, 'the worry is the error under use fatal';
        is .operator, '||', 'its operator';
    } }
}
{
    EVAL 'use fatal; *.succ ~~ 5';
    CATCH { default {
        isa-ok $_, X::WhateverCode::SmartMatch::LHS, 'a curried matchee under use fatal';
    } }
}
