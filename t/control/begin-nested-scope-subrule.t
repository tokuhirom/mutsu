use Test;

plan 6;

# A BEGIN nested in a routine whose regex calls a token, rule or regex of a
# scope around it as a subrule runs at parse time: the token is declared for
# its run only (#20166). None of the routines is ever called.

my ($token, $rule, $inner, $own, $regex);

sub with-token { my token t { x+ }; BEGIN $token = ~('axxb' ~~ /<t>/) }
is $token, 'xx', 'a token of the scope';

sub with-rule { my token d { \d+ }; my rule p { <d> '+' <d> }; BEGIN $rule = ~('1 + 2' ~~ /<p>/) }
is $rule, '1 + 2', 'a rule calling another token of the scope';

sub outer-scope {
    my token w { a };
    sub inner-scope { my token w { b }; BEGIN $inner = ~('ab' ~~ /<w>/) }
}
is $inner, 'b', 'the innermost declaration of a name';

sub declares-own { BEGIN { my token own { z+ }; $own = ~('yzz' ~~ /<own>/) } }
is $own, 'zz', 'a token the BEGIN declares itself';

sub with-regex { my regex r { a .*? c }; BEGIN $regex = ~('xabcbc' ~~ /<r>/) }
is $regex, 'abc', 'a regex of the scope';

sub declares-hidden { my token hidden-after { q }; BEGIN 1 }
is (try 'q' ~~ /<hidden-after>/).so, False, 'the token stays lexical to its scope';
