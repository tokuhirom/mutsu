use Test;
use MONKEY-TYPING;

# A value of a core type does the role that an `augment` composes (#25190).

plan 8;

role Marked { method marked { "m" ~ self } }
augment class Int does Marked { }

ok 5 ~~ Marked, 'a value does the role';
ok Int ~~ Marked, 'so does the type object';
nok "a" ~~ Marked, 'a value of another type does not';
is 5.marked, "m5", 'the method of the role';

sub f(Marked $x) { "f$x" }
my $five = 5;
is f($five), "f5", 'a parameter of the role takes it';
my Marked $held = 7;
is $held, 7, 'a variable of the role holds it';

multi g(Marked $x) { "role" }
multi g($x) { "any" }
is g($five), "role", 'the candidate with the role';
my $text = "a";
is g($text), "any", 'the other one for a string';
