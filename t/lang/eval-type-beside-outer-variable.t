use Test;

# The code of an `EVAL` declares a type named like a variable around the `EVAL`
# (#25784): the word is the type, `$Kind` the variable.

plan 20;

{
    my $Kind = 3;
    is EVAL('my class Kind { }; $Kind'), 3, 'a class beside an outer variable';
    is EVAL('my enum Kind <a b>; $Kind'), 3, 'an enum';
    is EVAL('my subset Kind of Int; $Kind'), 3, 'a subset';
    is EVAL('my role Kind { }; $Kind'), 3, 'a role';
    is EVAL('my class Kind { }; Kind.^name'), 'Kind', 'the word is the type';
    is $Kind, 3, 'the variable outside is unchanged';
    EVAL 'my class Kind { }; $Kind = 5';
    is $Kind, 5, 'an assignment in the EVAL reaches it';
}
sub f($Kind) { EVAL 'my class Kind { }; sub g { $Kind }; ($Kind, g).join(",")' }
is f(4), '4,4', 'a parameter, also from a routine';
{
    my $K = 3;
    is EVAL('my class K { method m { $K } }; K.m'), 3, 'a method reads the variable';
    is EVAL('my subset K of Int where * > 2; (5 ~~ K, 1 ~~ K, $K).join(",")'), 'True,False,3', 'the subset still checks';
    is EVAL('my enum K <a b>; (K::a, K(1), $K).join(",")'), 'a,b,3', 'the enum still has its keys';
    is EVAL('my class K { has $.x }; K.new(x => $K).x'), 3, 'the class still builds';
    is EVAL('(do { my class K { method q { 8 } }; K.q + $K }) + $K'), 14, 'a class in an inner block';
    my $made = EVAL 'my class K { method q { 7 } }; sub { K.q ~ $K }';
    is $made(), '73', 'a closure the EVAL returns';
}
{
    my \T = 3;
    is EVAL('my class T { method q { 8 } }; T.q'), 8, 'a type hides a term around';
    is T, 3, '... which is unchanged';
}
{
    my class A { method m { 1 } }
    is EVAL('my class A { method m { 2 } }; A.m') ~ A.m, '21', 'a type hides a type around';
}
{
    my $Kind = 4;
    is EVAL('my enum Kind <p q>; ::("Kind").raku'), 'Kind', 'the type by its name at run time';
    { my class Kind { }; is ::('Kind').raku, 'Kind', '... without an EVAL'; }
    is ::('$Kind'), 4, '... and the variable by its own';
}
