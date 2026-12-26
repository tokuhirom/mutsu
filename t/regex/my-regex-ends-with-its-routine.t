use v6;
use Test;

# A `my regex` declared in a routine, a loop or a closure is the `&name` of
# that scope: it hides an outer rule only there, and what was made in the
# scope goes on using it.

plan 25;

my regex g { b }

class A { method m { my regex g { a }; ~("a" ~~ &g) } }
is A.m, 'a', 'a regex of a method';
is ~("b" ~~ &g), 'b', 'the outer regex is back after the method';
is ~("b" ~~ /<g>/), 'b', '... and as a subrule';
is "b".subst(/<g>/, 'x'), 'x', '... and in .subst';

sub in-sub { my token g { a }; ~("a" ~~ /<g>/) }
is in-sub(), 'a', 'a token of a sub';
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after the sub';

my $closure = -> { my rule g { a }; ~("a" ~~ /<g>/) };
is $closure(), 'a', 'a rule of a closure';
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after the closure';

for ^2 { my regex g { a }; "a" ~~ /<g>/ }
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after a loop';

is (1..2).map({ my regex g { a }; ~("a" ~~ /<g>/) }).join, 'aa', 'a regex of a map block';
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after the map';

is (gather { my regex g { a }; take ~("a" ~~ /<g>/) }).join, 'a', 'a regex of a gather';
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after the gather';

my $anonymous = sub { my regex g { a }; ~("a" ~~ /<g>/) };
is $anonymous(), 'a', 'a regex of an anonymous sub';
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after the anonymous sub';

sub dies { my regex g { a }; die "x" }
try dies();
is ~("b" ~~ /<g>/), 'b', 'the outer regex is back after a routine that died';

# What was made in the scope keeps the scope's regex.
sub literal { my regex g { a }; /<g>+/ }
my $literal = literal();
is ~("aab" ~~ $literal), 'aa', 'a regex literal returned from a sub';

sub in-closure { my regex g { a }; -> $s { ~($s ~~ /<g>/) } }
is in-closure()("ba"), 'a', 'a closure returned from a sub';

sub code-object { my regex g { a }; &g }
is ~("ba" ~~ code-object()), 'a', 'the code object returned from a sub';

sub nested { my regex g { a }; sub n($s) { ~($s ~~ /<g>/) }; &n }
is nested()("ba"), 'a', 'a sub nested beside the regex';

sub calls-another { my regex h { b }; my regex k { a <h> }; /<k>/ }
is ~("ab" ~~ calls-another()), 'ab', 'a regex that calls another one of the sub';

my ($from-block, $literal-from-block);
{
    my regex only-here { a };
    $from-block = -> $s { ~($s ~~ /<only-here>/) };
    $literal-from-block = /<only-here>/;
}
is $from-block("ba"), 'a', 'a closure made in a block';
is ~("ba" ~~ $literal-from-block), 'a', 'a regex literal made in a block';

sub per-call($x) { my regex g { $x }; /<g>/ }
my ($p, $q) = per-call("a"), per-call("b");
is ~("ab" ~~ $p) ~ ~("ab" ~~ $q), 'ab', 'each call has a regex of its own';

sub other { "b" ~~ /<unseen>/ }
declares-and-ends();
sub declares-and-ends { my regex unseen { b }; "b" ~~ /<unseen>/ }
dies-ok { other() }, 'a sub does not see a regex of a sub that has returned';
