use Test;

# A `my subset` of a block that takes the name of a core type, or of a subset
# around the block, means nothing to code written outside the block (#24157).

plan 28;

my &closure = -> UInt:D $a { $a };
sub takes(UInt $a) { $a }
sub returns(--> UInt) { 3 }
multi picks(UInt $x) { "UInt $x" }
multi picks($x) { "any $x" }
class C {
    has UInt $.n is rw;
    has UInt @.list;
    method takes(UInt $x) { $x }
    multi method picks(UInt $x) { "UInt $x" }
    multi method picks($x) { "any $x" }
}

is closure(3), 3, 'a closure before the block';
{
    my subset UInt of Int where * > 5;
    is closure(3), 3, 'a closure called in the block';
    is takes(3), 3, 'a sub';
    is returns(), 3, 'a return type';
    is picks(3), 'UInt 3', 'a multi';
    is C.new(n => 3).n, 3, 'an attribute that .new sets';
    my $c = C.new;
    $c.n = 3;
    is $c.n, 3, 'an attribute assigned in the block';
    $c.list.push(3);
    is-deeply $c.list.List, (3,), 'the elements of an attribute';
    is C.takes(3), 3, 'a method';
    is C.picks(3), 'UInt 3', 'a multi method';

    nok 3 ~~ UInt, 'the block itself reads its own subset';
    is (-> UInt:D $u { $u })(7), 7, 'as the type of a parameter';
    dies-ok { (-> UInt:D $u { $u })(3) }, 'which it checks';
    dies-ok { my UInt $x = 3 }, 'as the type of a variable';
    is UInt.^name, 'UInt', 'under its own name';
}
is closure(4), 4, 'a closure after the block';
ok 3 ~~ UInt, 'the core type after the block';
unlike &takes.signature.raku, /CORE/, 'the signature shows the type by its own name';

{
    my subset Str of Int where * > 5;
    sub own(Str $v) { $v }
    is own(6), 6, 'a subset of another base';
}
sub text(Str $v) { $v }
is text("a"), 'a', 'beside a sub after the block';

subset Above of Int where * > 1;
multi above(Above $x) { "above $x" }
multi above($x) { "any $x" }
{
    my subset Above of Int where * > 5;
    is above(3), 'above 3', 'a subset of the program in a multi';
    nok 3 ~~ Above, 'and the one of the block';
}
is above(3), 'above 3', 'after the block';

throws-like { takes(-1) }, X::TypeCheck::Binding, 'the message names the type as written',
    message => /'expected UInt but got Int'/;

# A parameter of a core role binds its argument as it does without the block.
{
    my class Positional { has $.v }
    my class Associative { }
}
sub count(Positional $w) { my $n = 0; $n++ for $w; $n }
is count([1, 2, 3]), 3, 'a Positional parameter has no item container';
is count((1, 2).Seq), 2, 'and takes a Seq';
sub count-defined(Positional:D $w) { my $n = 0; $n++ for $w; $n }
is count-defined([1, 2, 3]), 3, 'with a smiley';
sub count-pairs(Associative $w) { my $n = 0; $n++ for $w; $n }
is count-pairs({ a => 1, b => 2 }), 2, 'an Associative parameter has none either';
