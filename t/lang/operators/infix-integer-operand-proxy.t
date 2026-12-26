use v6;
use Test;

# The integer operators read an operand that is a Proxy or a reference to an
# element of a Buf.

plan 23;

my \two = 2;
my $buf = Buf.new(9, 49);
is-deeply $buf.map(* +^ two).List, (11, 51), 'Buf element +^';
is-deeply $buf.map(* +| two).List, (11, 51), 'Buf element +|';
is-deeply $buf.map(* +& 8).List, (8, 0), 'Buf element +&';
is-deeply $buf.map(* +< two).List, (36, 196), 'Buf element +<';
is-deeply $buf.map(* +> two).List, (2, 12), 'Buf element +>';
is-deeply $buf.map(* gcd two).List, (1, 1), 'Buf element gcd';
is-deeply $buf.map(* lcm two).List, (18, 98), 'Buf element lcm';
is-deeply $buf.map(* %% two).List, (False, False), 'Buf element %%';
is-deeply $buf.map({ +^$_ }).List, (-10, -50), 'Buf element prefix +^';
is-deeply $buf.map(two +^ *).List, (11, 51), 'on the right';

my $x := Proxy.new(FETCH => { 9 }, STORE => -> $, $v { });
is $x +^ two, 11, 'Proxy +^';
is two +^ $x, 11, 'Proxy on the right of +^';
is $x +| 2, 11, 'Proxy +|';
is $x +& 8, 8, 'Proxy +&';
is $x +< 1, 18, 'Proxy +<';
is $x +> 1, 4, 'Proxy +>';
is $x gcd 6, 3, 'Proxy gcd';
is $x lcm 2, 18, 'Proxy lcm';
is $x %% 2, False, 'Proxy %%';
is $x %% 3, True, 'Proxy %% 3';
is $x div 2, 4, 'Proxy div';
is $x mod 2, 1, 'Proxy mod';
is +^$x, -10, 'prefix +^';
