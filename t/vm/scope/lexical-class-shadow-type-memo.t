use Test;

# `$x ~~ T` remembers its answer per (receiver type, type). A repeat check
# answers from that memo without looking the name up in scope again, since
# the operand `T` was already evaluated where it was written (#21074). Each
# check below runs several times so later rounds hit the memo, and a name
# that means a different type in another scope must keep its own answer.

plan 14;

class Foo { }
my $outer = Foo.new;
sub outer-check($x) { $x ~~ Foo }

{
    my class Foo { }
    my $inner = Foo.new;
    my @got;
    for ^3 {
        @got.push: ($inner ~~ Foo, $outer ~~ Foo, outer-check($inner), outer-check($outer)).join(',');
    }
    is @got.unique.join('|'), 'True,False,False,True',
        'a lexical class shadowing a package class keeps separate answers';
}

{
    my @got;
    for ^3 { @got.push: ($outer ~~ Foo, outer-check($outer)).join(',') }
    is @got.unique.join('|'), 'True,True', 'the outer class answers after the inner scope';
}

{
    my constant Int = Str;
    my @got;
    for ^3 { @got.push: (1 ~~ Int, 'a' ~~ Int).join(',') }
    is @got.unique.join('|'), 'False,True', 'a constant shadowing a core type name is the operand';
}

{
    my @got;
    for ^3 { @got.push: (1 ~~ Int, 'a' ~~ Int).join(',') }
    is @got.unique.join('|'), 'True,False', 'the core type answers outside the constant scope';
}

role R { method m($x) { $x ~~ ::?CLASS } }
class A does R { }
class B does R { }
for ^2 {
    ok A.new.m(A.new), '::?CLASS in a role means the composing class (A ~~ A)';
    nok A.new.m(B.new), '::?CLASS in a role means the composing class (B !~~ A)';
}
ok B.new.m(B.new), '::?CLASS in a role means the composing class (B ~~ B)';

sub cap(::T $a, $b) { $b ~~ T }
{
    my @got;
    for ^3 { @got.push: (cap(1, 2), cap(1, 'x'), cap('s', 'x'), cap('s', 3)).join(',') }
    is @got.unique.join('|'), 'True,False,True,False', 'a type capture is checked as its bound type';
}

{
    my $str-type = Str;
    my $int-type = Int;
    my @got;
    for ^3 { @got.push: (42 ~~ $int-type, 42 ~~ $str-type).join(',') }
    is @got.unique.join('|'), 'True,False', 'a type object held in a variable';
}

{
    my @got;
    for ^3 { @got.push: ([1, 2] ~~ Positional, {a => 1} ~~ Positional, {a => 1} ~~ Associative).join(',') }
    is @got.unique.join('|'), 'True,False,True', 'containers against core roles';
}

subset Small of Int where * < 10;
{
    my @got;
    for ^3 { @got.push: (5 ~~ Small, 50 ~~ Small).join(',') }
    is @got.unique.join('|'), 'True,False', 'a subset still reads the value';
}

{
    my class Bar { }
    my $bar = Bar.new;
    my @got;
    for ^3 { @got.push: ($bar ~~ Bar, $outer ~~ Bar, $bar ~~ Any).join(',') }
    is @got.unique.join('|'), 'True,False,True', 'a lexical class with no package twin';
}
