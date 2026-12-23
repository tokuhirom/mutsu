use Test;

# A container whose element type is a coercion type converts what is stored in
# it, and its type names the coercion as `Int(Any)`. #23307

plan 36;

is Array[Int()].^name, 'Array[Int(Any)]', 'the name of a coercion among type arguments';
is Array[Int()].new.of.^name, 'Int(Any)', '.of';
{ my Array[Int()] $a; is $a.^name, 'Array[Int(Any)]', 'a scalar of the type' }
{ my Positional[Int()] $a; is $a.^name, 'Positional[Int(Any)]', 'a role with the coercion' }
{ my Array[Int()] $a; $a[0] = "4"; is-deeply $a[0], 4, 'a store that makes the array' }
{ my Array[Int()] $a; $a.push("4"); is-deeply $a[0], 4, 'a push that makes the array' }
{ my $a = Array[Int()].new("4"); is-deeply $a[0], 4, '.new' }
{ my $a = Hash[Int()].new; $a<b> = "4"; is-deeply $a<b>, 4, 'a hash store' }
sub opt(Array[Int()] $x?) { $x.^name }
is opt(), 'Array[Int(Any)]', 'an omitted parameter';
class Holder { has Array[Int()] $.x }
is Holder.new.x.^name, 'Array[Int(Any)]', 'an unset attribute';
is &opt.signature.raku, ':(Array[Int(Any)] $x?)', 'a signature';
{
    my Int() @a = "4", "5";
    is-deeply @a.List, (4, 5), 'a list assignment';
    @a[2] = "6";
    is-deeply @a[2], 6, 'an element store';
    @a[3, 4] = "7", "8";
    is-deeply @a[3, 4], (7, 8), 'a slice store';
    @a.append("9");
    is-deeply @a[5], 9, 'append';
    @a[0] = "3";
    is-deeply @a[0], 3, 'a store over an element';
    @a[0] ~= "1";
    is-deeply @a[0], 31, 'a string op';
    my $r := @a[0];
    $r = "2";
    is-deeply @a[0], 2, 'a store through a bound element';
    @a[0] = Nil;
    is-deeply @a[0], Int, 'Nil leaves the target type';
    dies-ok { @a[0] = "x" }, 'a value that does not convert';
}
{
    my Int() %h = a => "4";
    %h.push("b" => "5");
    is-deeply %h.sort.List, (a => 4, b => 5), 'hash assignment and push';
    %h<c d> = "6", "7";
    is-deeply %h<c d>, (6, 7), 'a hash slice';
}
{ my Array() @a; @a[0] = (1, 2); is-deeply @a[0], $[1, 2], 'an Array() element' }

class C {
    has Int() @.a is rw = "1", "2";
    has Int() %.h is rw = x => "1";
    has Int() $.s is rw;
    has Int() @!p;
    method private { @!p = "1", "2"; @!p.append("3"); @!p.List }
}
{
    my $c = C.new;
    is-deeply $c.a.List, (1, 2), 'the default of an array attribute';
    is-deeply $c.h<x>, 1, 'the default of a hash attribute';
    $c.a.push("3");
    is-deeply $c.a.List, (1, 2, 3), '... then a push';
    $c.a[3] = "4";
    is-deeply $c.a.List, (1, 2, 3, 4), '... and a store';
    $c.a = "5", "6";
    is-deeply $c.a.List, (5, 6), 'an assignment through the accessor';
    $c.h = y => "7";
    is-deeply $c.h.List, (y => 7,), '... of a hash';
    $c.s = "8";
    is-deeply $c.s, 8, '... of a scalar';
    is-deeply $c.private, (1, 2, 3), 'an assignment in a method';
}
{
    my $c = C.new(a => ("1", "2"), h => { z => "3" }, s => "4");
    is-deeply $c.a.List, (1, 2), 'an array argument';
    is-deeply $c.h<z>, 3, 'a hash argument';
    is-deeply $c.s, 4, 'a scalar argument';
}
{
    class D { has Int() @.a; submethod BUILD { @!a = "1", "2" } }
    is-deeply D.new.a.List, (1, 2), 'an assignment in BUILD';
}
nok Array[Int].new ~~ Array[Int()], 'an Array[Int] is no Array[Int()]';
