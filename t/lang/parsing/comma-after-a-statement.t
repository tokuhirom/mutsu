use Test;

plan 13;

# a statement that is no term has no list to go on with
for 'if 1 { 1 }, 5', 'for 1 { 1 }, 5', 'given 1 { 1 }, 5', 'loop { last }, 5', 'when 1 { }, 5' -> $code {
    throws-like $code, X::Syntax::Confused, message => /'Strange text after block'/, $code;
}
for ', 5', '; , 5', 'sub f { }; , 5' -> $code {
    throws-like $code, X::Syntax::InfixInTermPosition, infix => ',', "a comma first: $code";
}

is EVAL('sub f { 1 }, sub g { 2 }; f() + g()'), 3, 'subs in a list';
is EVAL('my class A { method m { 1 }, method n { 2 } }; A.m + A.n'), 3, 'methods in a list';
is EVAL('my class A { has $.x = 1, has $.y = 2 }; A.new.x'), 1, 'attributes in a list';
is EVAL('my class A { }, my class B { }; B.^name'), 'B', 'classes in a list';
is EVAL('sub f { 1 },
sub g { 2 }; g()'), 2, 'over two lines';
