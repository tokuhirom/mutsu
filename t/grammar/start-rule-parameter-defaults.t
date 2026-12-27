use v6;
use Test;

# The parameters of a start rule take their defaults, as a called rule's do.

plan 12;

grammar Named { token TOP(:$x = 1) { a ** {$x} { make $x } } }
is Named.parse("a").made, 1, 'a named parameter takes its default';
is Named.parse("aa", args => \(:x(2))).made, 2, 'an argument replaces it';
is Named.parse("a").made, 1, 'the argument does not stay for the next parse';

grammar Pos { token TOP($x = 1, $y = $x + 1) { a ** {$x} b ** {$y} } }
ok Pos.parse("abb"), 'a default reads an earlier parameter';
ok Pos.parse("aabbb", args => (2,)), '... which an argument set';
nok Pos.parse("ab"), 'the default is what is matched';

grammar Arr { token TOP(@x = (1, 2)) { a ** {+@x} } }
ok Arr.parse("aa"), 'an array parameter takes its default';

grammar Dyn { token TOP(:$*x = 1) { <b> }; token b { a { make $*x } } }
is Dyn.parse("a")<b>.made, 1, 'a dynamic parameter reaches the called rules';

my $x = 5;
grammar Outer { token TOP($x = 1) { a { make $x } } }
is Outer.parse("a").made, 1, 'the parameter hides an outer variable';
is $x, 5, '... and leaves it alone';

grammar Colon { token TOP(:$x = 1) { <t(:$x)> }; token t(:$x = 3) { $x } }
ok Colon.parse("2", args => \(:x(2))), ':$x passes the value on';
ok Colon.parse("3", :rule<t>), 'any rule can be the start rule';
