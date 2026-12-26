use v6;
use Test;

# "Cannot resolve caller" names the types of the arguments, and their values
# when a candidate has a `where`: the types may well fit then.

plan 21;

sub message(&code) {
    CATCH { default { return .message.lines[0].subst(/'; none of these' .*/, '') } }
    code();
    'no error';
}

{
    multi f($x where 3) { }
    is message({ f(5) }), 'Cannot resolve caller f(5)', 'a value';
    my ($seven, $text) = 7, 'text';
    is message({ f($seven) }), 'Cannot resolve caller f(7)', 'in a variable';
    is message({ f($text) }), 'Cannot resolve caller f(text)', 'a string';
    is message({ f([1, 2]) }), 'Cannot resolve caller f([1 2])', 'an array';
    is message({ f(Int) }), 'Cannot resolve caller f((Int))', 'a type object';
    is message({ f('a' x 23) }), 'Cannot resolve caller f(' ~ 'a' x 23 ~ ')', '23 characters stand';
    is message({ f('a' x 24) }), 'Cannot resolve caller f(' ~ 'a' x 20 ~ '...)', 'longer text is cut';
}
{
    multi f($x where 3, :$y, :$z) { }
    is message({ f(5, :y(2)) }), 'Cannot resolve caller f(5, :y(2))', 'a named argument';
    is message({ f(:y, 5) }), 'Cannot resolve caller f(5, :y)', 'goes last';
    is message({ f(5, :!z) }), 'Cannot resolve caller f(5, :!z)', 'a negated one';
}
{
    my class Q { has $.v; multi method m($x where 3) { } }
    is message({ Q.new(v => 1).m(4) }), 'Cannot resolve caller m(Q.new(v => 1): 4)', 'a method';
    is message({ Q.m(4) }), 'Cannot resolve caller m((Q): 4)', 'of a type object';
}
{
    my class Q { method gist { 'shown' } }
    my class Bad { method gist { die 'no gist' } }
    multi f($x where 3) { }
    is message({ f(Q.new) }), 'Cannot resolve caller f(shown)', 'a gist of its own';
    is message({ f(Bad.new) }), 'Cannot resolve caller f(Bad)', 'one that dies';
}
{
    multi f(Int $x) { }
    multi f(Str $x) { }
    my $x = 1.5;
    is message({ f($x) }), 'Cannot resolve caller f(Rat:D)', 'types without a condition';
}

# A mixture of plain candidates and ones that are tried is refused by the call,
# not when the program compiles.
{
    multi f(Int $a where 1) { 1 }
    multi f(Str $a) { 2 }
    is message({ f(1.5) }), 'Cannot resolve caller f(1.5)', 'a where beside a plain candidate';
    multi g(Int $a, :$x) { 1 }
    multi g(Str $a) { 2 }
    is message({ g(1.5) }), 'Cannot resolve caller g(Rat:D)', 'a named parameter beside one';
    multi h(Int $a) { 1 }
    multi h(3) { 2 }
    is message({ h('a') }), 'Cannot resolve caller h(Str:D)', 'a literal beside one';
}
throws-like 'multi f(Int $a where 1) { }; multi f(Str $a where 1) { }; f(1.5)',
    X::TypeCheck::Argument, 'conditions alone are refuted';
throws-like 'multi f(Int $a) { }; multi f(Str $a) { }; f(1.5)',
    X::TypeCheck::Argument, 'and so are plain candidates';
throws-like 'multi f(Int $a where 1) { }; multi f(Str $a, $b) { }; f(1.5)',
    X::TypeCheck::Argument, 'one of another arity does not count';
