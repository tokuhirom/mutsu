use Test;

# #22962, part 6: more constructs that rakudo 2026.11 parses and
# mutsu-syntax rejected. Expectations are rakudo's.

plan 9;

my $x = 3;
is $x\ ², 9, 'a superscript power after an unspace';
is $x\ i, 3i, 'the i postfix after an unspace';
sub postfix:<ms>($a) { $a * 2 }
is $x\ms, 6, 'a declared postfix right after a backslash';
sub postcircumfix:<⟨ ⟩>($a, $b) { $b }
is $x\ ⟨1⟩, 1, 'a declared postcircumfix after an unspace';
$_ = -3;
is .Int::abs, 3, 'a class-qualified method on the topic';
my $r = anon token a { a };
is ~("a" ~~ $r), 'a', 'anon token with a name';
my $s = token :: { b };
is ~("b" ~~ $s), 'b', 'token :: { }';
is (:&infix:<+>).key, 'infix:<+>', ':&infix:<+> keys the operator name';
is (:&infix:<+>).value()(1, 2), 3, ':&infix:<+> holds the operator';
