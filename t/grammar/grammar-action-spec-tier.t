use Test;

# Grammar action methods run by the specializing tier (ADR-22739): `make`,
# `$<name>`, `.made`, a Match's truth and `$/.values[k]` compile into the
# method's body. Each action runs past the settle point; the results must be
# those of its frame.

plan 6;

my constant N = 1200;

grammar Num {
    token TOP { <hundreds>? <unit> }
    token hundreds { <digit> 'h' }
    token unit { <digit> }
    token digit { <one> | <two> | <three> }
    token one { '1' }
    token two { '2' }
    token three { '3' }
}

class Actions {
    method TOP($/) { make ($<hundreds> ?? $<hundreds>.made !! 0) + $<unit>.made }
    method hundreds($/) { make $<digit>.made * 100 }
    method unit($/) { make $<digit>.made }
    method digit($/) { make $/.values[0].made }
    method one($/) { make 1 }
    method two($/) { make 2 }
    method three($/) { make 3 }
}

my @inputs = <1 2h3 3 1h1 2h2 3h1>;
my $sum = 0;
for ^N { $sum += Num.parse(@inputs[$_ % @inputs], actions => Actions).made }
is $sum, N div 6 * (1 + 203 + 3 + 101 + 202 + 301), 'actions compute the parse';

my $m = Num.parse('3h2', actions => Actions);
is $m.made, 302, 'the top match carries the made value';
is $m<hundreds>.made, 300, 'an inner match carries its own';

# A grammar method `values` shadows the built-in one on its matches.
grammar Shadow is Num {
    method values() { (42,) }
}
class ShadowActions is Actions {
    method digit($/) { make $/.values[0] }
}
is Shadow.parse('1', actions => ShadowActions).made, 42, 'a user `values` is called';

# Actions as a type object and as an instance take the same bodies.
my $inst = Actions.new;
my $isum = 0;
for ^N { $isum += Num.parse(@inputs[$_ % @inputs], actions => $inst).made }
is $isum, $sum, 'an actions instance';

# A lexical `make` takes the call from the built-in.
{
    my $calls = 0;
    my sub make($v) { $calls++; $*MADE-HOOK = $v }
    my $*MADE-HOOK;
    class Lexical {
        method TOP($/) { make 7 }
    }
    grammar One { token TOP { 'x' } }
    One.parse('x', actions => Lexical) for ^N;
    is $calls, N, 'a lexical make is the one called';
}
