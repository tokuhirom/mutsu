use Test;

# Rakudo agrees with every answer here.

plan 17;

class A { class B { method x { "outer" } } }
{
    my class A { class B { method x { "inner" } } }
    is A::B.x, 'inner', '`A::B` starts at the lexical `A`';
    my A::B $v .= new;
    is $v.x, 'inner', '... as the type of a variable';
    sub f(A::B $b) { $b.x }
    is f(A::B.new), 'inner', '... as the type of a parameter';
}
is A::B.x, 'outer', '`A::B` is the outer one after the block';

role Q { method q { "global" } }
{
    my role Q { method q { "lexical" } }
    my class K does GLOBAL::Q { }
    is K.new.q, 'global', '`does GLOBAL::Q` behind a lexical role `Q`';
    my class L does Q { }
    is L.new.q, 'lexical', '`does Q` is the lexical one';
    my class M is GLOBAL::Q { }
    is M.new.q, 'global', '`is GLOBAL::Q` puns the package one';
    is (Any but GLOBAL::Q).q, 'global', '`but GLOBAL::Q`';
}

do { { my class T9 { }; T9.^name } }
ok ::("T9") ~~ Failure, 'a class of a tail block ends with the block';
do { { my enum E9 <x9 y9>; x9 } }
ok ::("E9") ~~ Failure, '... and an enum';
do { { my subset S9 of Int; 1 } }
ok ::("S9") ~~ Failure, '... and a subset';
my $r = do { { my class U9 { }; U9 } };
is $r.^name, 'U9', 'the block answers its class';
ok ::("U9") ~~ Failure, '... whose name is still gone';

for <$?MODULE $?CLASS $?ROLE> -> $name {
    throws-like $name, X::Undeclared, symbol => $name,
        "$name outside of what it names is not declared";
}
is EVAL('module M9 { our sub f { $?MODULE.^name } }; M9::f()'), 'M9',
    '$?MODULE inside a module';
