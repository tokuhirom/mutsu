use Test;

# A sub that calls or reads a built-in routine means that routine, also when
# the scope that calls the sub declares a `my sub` of the name (#25877).

plan 29;

sub upper { uc("a") }
sub absolute { abs(-1) }
sub total { sum(1, 2) }
sub value { &uc }
sub pushed { my @a = 1; push @a, 2; @a }
sub popped { my @a = 1, 2; pop(@a), @a.elems }
sub mapped { map { $_ + 1 }, 1, 2 }
sub joined { join("-", 1, 2) }
my &closure = { abs(-1) };
class Kind { method absolute { abs(-1) } }

{
    my sub uc($a) { "sub" }
    my sub abs($a) { "sub" }
    my sub sum(*@a) { "sub" }
    my sub push(*@a) { "sub" }
    my sub pop($a) { "sub" }
    my sub map(*@a) { "sub" }
    my sub join(*@a) { "sub" }
    is upper(), 'A', 'uc in a sub';
    is absolute(), 1, 'abs';
    is total(), 3, 'sum over several arguments';
    is value()("a"), 'A', '&uc';
    is-deeply pushed(), [1, 2], 'push';
    is-deeply popped(), (2, 1), 'pop';
    is-deeply mapped().List, (2, 3), 'map';
    is joined(), '1-2', 'join';
    is closure(), 1, 'a closure';
    is Kind.absolute, 1, 'a method';
    is uc("a"), 'sub', 'the block itself means its own';
    is &abs(1), 'sub', '... by &name too';
    is sum(1, 2), 'sub', '... with several arguments';
}

sub caller-of($code) {
    my sub abs($a) { "sub" }
    $code() ~ abs(1)
}
is caller-of(&absolute), '1sub', 'a sub declared in a routine';

sub inner {
    my sub abs($a) { "in" }
    my class Local { method m { abs(-1) } }
    is Local.m, 'in', 'a method of a class in the scope';
    is (-1, 2).map({ abs($_) }).join(' '), 'in in', 'a block';
    is EVAL('abs(-1)'), 'in', 'an EVAL';
    is "b".subst(/b/, { abs(1) }), 'in', 'the block of a subst';
}
inner;

if 1 {
    sub lc($a) { "in" }
    is lc("A"), 'in', 'a sub of a branch';
    is (lc("A") for 1..2).join(' '), 'in in', '... in a loop there';
}
is lc("A"), 'a', '... and after the branch';

class Own {
    sub tc($a) { "class" }
    method m { tc("a") }
    method n { (1, 2).map({ tc("a") }).join(' ') }
}
is Own.m, 'class', 'a sub of a class body';
is Own.n, 'class class', '... in a block of a method';
is tc("a"), 'A', '... and outside';

{
    multi flip(Int $a) { "multi" }
    is flip(12), 'multi', 'a multi candidate';
    is flip("ab"), 'ba', '... beside the built-in';
}

{
    my sub push(*@a) { "sub" }
    my @a = 1;
    &CORE::push(@a, 2);
    is-deeply @a, [1, 2], '&CORE::push beside a sub push';
}

{
    my ($calls, $text) = 0, "a\n";
    my $handle = Str.^lookup("chomp").wrap(method (|) { $calls++; callsame });
    is &chomp($text), 'a', 'a built-in routine over a wrapped method, called as a value';
    is $calls, 1, '... runs the wrapper';
    Str.^lookup("chomp").unwrap($handle);
}
