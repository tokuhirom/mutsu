use Test;

# An assignment to what a block answers, and the places where rakudo refuses one.

plan 37;

# Valid: the block answers a container, also inside a larger statement.
{
    my ($x, $y) = 1, 2;
    my $z = do { $x } = 5;
    is-deeply ($x, $z), (5, 5), 'in the initializer of a declaration';
    $y = do { $x } = 6;
    is-deeply ($x, $y), (6, 6), 'in the source of another assignment';
    is (do { $x } = 7), 7, 'as an argument in parentheses';
    my @got;
    @got.push: do { $x } = 8;
    is-deeply @got, [8], 'as an argument';
    my $w = try { $x } = 9;
    is-deeply ($x, $w), (9, 9), 'through `try`';
    do { $x } = 10 if True;
    is $x, 10, 'with a modifier behind it';
    do { $x } = 1 Z 2;
    is-deeply $x.List, ((1, 2),), 'a list infix belongs to the source';
}
sub returned { my $x = 1; return do { $x } = 5 }
is returned(), 5, 'behind `return`';

# Refused when the assignment runs, with the value named.
sub refuses(Str $code, Str $message) {
    throws-like { EVAL $code }, X::Assignment::RO, $code,
        message => /^ 'Cannot modify an immutable ' $message/;
}
refuses '{ 1 } = 3',                   'Block';
refuses 'my $x = { 1 } = 3',           'Block';
refuses '-> $x { 1 } = 3',             'Block';
refuses 'my $x = sub { 1 } = 3',       'Sub';
refuses 'my $x = sub f { } = 3',       'Sub (&f)';
refuses 'my $x = class A { } = 3',     "'A' type object";
refuses 'gather { take 1 } = 3',       'Seq';
refuses 'my $x = gather { take 1 } = 3', 'Seq';
refuses 'eager { 1 } = 3',             'Int (1)';
refuses 'once { 1 } = 3',              'Int (1)';
refuses 'start { 1 } = 3',             'Promise';
refuses 'supply { 1 } = 3',            'Supply';
refuses 'react { 1 } = 3',             'Nil value';
refuses 'BEGIN { 1 } = 3',             'Int (1)';
refuses 'class B { method m { self = 3 } }; B.new.m',     'B (B.new)';
refuses 'class C { method m { say self = 3 } }; C.new.m', 'C (C.new)';
refuses 'class D { method m { say self = 3 } }; D.m',     "'D' type object";

# Refused at compile time.
throws-like 'self = 3', X::Syntax::Self::WithoutObject, '`self` outside of a method';
throws-like 'sub f { self = 3 }', X::Syntax::Self::WithoutObject, '... and in a routine';
for 'abs , 3', 'my @a = 1, uc , 3', 'exit , 3', 'say min , 3' -> $code {
    throws-like $code, X::Syntax::InfixInTermPosition, $code, infix => ',';
}
throws-like 'say=3', X::Obsolete, 'a glued `=` behind `say`';
throws-like 'reverse=3', X::Obsolete, '... and behind `reverse`';

# Names that are terms, keys or variables stay what they are.
is (rand , 3).elems, 2, '`rand` is a term';
is-deeply { any => 3 }, { 'any' => 3 }, 'a pair key';
{
    my \sort = 2;
    is-deeply (sort , 3), (2, 3), 'a declared term with the name of a routine';
}
is EVAL('my $self = 3; $self = 4; $self'), 4, 'a variable `$self`';
