use Test;

# A symbol glued after a term is a postfix operator only where one is declared.
# Otherwise the unit does not compile, and nothing of it runs.

plan 20;

sub refused(Str $source) { my $*ran = False; my $r = try $source.EVAL; $!.^name ~ ($*ran ?? ' ran' !! '') }

is refused('$*ran = True; 3§'), 'X::Syntax::Confused', 'an undeclared symbol';
is refused('$*ran = True; 3§; 4'), 'X::Syntax::Confused', '... before another statement';
is refused('$*ran = True; my $x = 3; $x!'), 'X::Syntax::Confused', 'a final !';
is refused('$*ran = True; 3!;'), 'X::Comp::AdHoc', 'a ! with something after it negates nothing';
is refused('$*ran = True; (3!)'), 'X::Comp::AdHoc', '... a closing parenthesis';
is refused('$*ran = True; 3! + 1'), 'X::Comp::AdHoc', '... a spaced infix';
is refused('$*ran = True; my @a = 3!, 4'), 'X::Syntax::CannotMeta', '... a comma';
is refused('$*ran = True; 3.!'), 'X::Syntax::Malformed', 'the dotted form';
is refused('$*ran = True; 3.§'), 'X::Syntax::Malformed', 'the dotted form of a symbol';
is refused('{ sub postfix:<!>($x) { 7 } }; 3!'), 'X::Syntax::Confused', 'declared in a closed block';
is refused('my $r = 3!; sub postfix:<!>($x) { 7 }; $r'), 'X::Comp::AdHoc', 'declared further down';

try '3§'.EVAL;
like $!.message, /^ 'Bogus postfix'/, 'the message of an undeclared symbol';
try '3! + 1'.EVAL;
is $!.message, 'Negation metaoperator not followed by valid infix', 'the message of a dangling !';

{
    sub postfix:<!>($x) { [*] 1..$x }
    is 4!, 24, 'a declared postfix';
    is 4! + 1, 25, '... before an infix';
    is 4.!, 24, '... dotted';
    is '3!'.EVAL, 6, '... in an EVAL';
}
{
    my &postfix:<§> = { $_ + 1 };
    is 3§, 4, 'a postfix held by a variable';
}
{
    sub infix:<¤>($a, $b) { $a * $b }
    is (3¤ 4), 12, 'a declared infix glued to its left operand';
}
is (5 ?? 3!! 4), 3, 'the !! of a ternary glued to a term';
