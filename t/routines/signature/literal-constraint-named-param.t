use Test;

# A literal written before a parameter constrains that parameter: the
# argument is smartmatched against it (#20466).

plan 8;

sub f('multi' :$m!) { "ok $m" }
is f(:m<multi>), 'ok multi', 'a string literal before a named parameter';
dies-ok { f(:m<other>) }, 'a non-matching named argument does not bind';

sub g(42 :$n) { $n }
is g(:n(42)), 42, 'a numeric literal before a named parameter';

sub h('a' $x) { $x }
is h('a'), 'a', 'a literal before a positional parameter';
dies-ok { h('b') }, 'a non-matching positional argument does not bind';

sub w('x' :$m where *.chars == 1) { 'w' }
is w(:m<x>), 'w', 'combined with a where clause';

multi sub t(Int \T, Mu $w is raw;; 'multi' :$multiness!, *%rest --> Str) { 'multi' }
is t(Int, 1, :multiness<multi>), 'multi', 'Traced::Routine\'s multi candidate';

sub k(0) { 'zero' }
is k(0), 'zero', 'a bare literal parameter is unchanged';
