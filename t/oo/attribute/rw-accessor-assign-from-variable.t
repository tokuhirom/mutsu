use Test;

# `$obj.attr = $x`: the right side is a variable, a type object, an enum value
# or a block. Each takes the short store of a plain `is rw` accessor
# (`vm_accessor_write_lane.rs`) and must behave as any other assignment does.

plan 24;

enum Colour <Red Green>;
class P { has $.any is rw; has Int $.int is rw; has Int() $.co is rw; has &.code is rw;
          has @.list is rw; has P $.next is rw; has Int:D $.def is rw = 1 }
class C is P { }

{
    my $p = P.new;
    my $x = 1;
    for ^3 { $x = $_; $p.any = $x }
    is $p.any, 2, 'the last value of the variable is stored';
    $x = 9;
    is $p.any, 2, 'a later write to the variable leaves the attribute alone';
    $p.any = 5;
    is $x, 9, 'and a later store leaves the variable alone';
}

{
    my $p = P.new;
    my $x = 3;
    my $inc = { $x++ };
    $inc();
    $p.any = $x;
    $inc();
    is $p.any, 4, 'a variable a closure captured is read, not aliased';
}

{
    my $p = P.new;
    my $q = C.new(any => 'inner');
    $p.next = $q;
    ok $p.next === $q, 'an object from a variable is the same object';
    $q.any = 'changed';
    is $p.next.any, 'changed', 'and stays shared';
    $p.next.any = $q;
    ok $q.any === $q, 'a store through a chain of accessors reaches the object';
}

{
    my $p = P.new;
    my $s = 'str';
    throws-like { $p.int = $s }, X::TypeCheck::Assignment, 'a typed attribute checks the variable';
    ok !$p.int.defined, 'and keeps its old value';
    $s = '42';
    $p.co = $s;
    is-deeply $p.co, 42, 'a coercing attribute converts the variable';
}

{
    my $p = P.new;
    $p.any = Int;
    ok $p.any === Int, 'a type object is stored';
    $p.int = 3;
    $p.int = Int;
    ok $p.int === Int, 'a typed attribute takes its own type object';
    throws-like { $p.int = Str }, X::TypeCheck::Assignment, 'and refuses another';
    throws-like { $p.def = Int }, X::TypeCheck::Assignment, 'a :D attribute refuses the type object';
    my $t = Any;
    $p.any = $t;
    ok $p.any === Any, 'a type object from a variable';
}

{
    my $p = P.new;
    $p.any = Green;
    ok $p.any === Green, 'an enum value is stored';
    my $n = 0;
    $p.any = { $n += $_ };
    $p.any.(3);
    is $n, 3, 'a block is stored as a closure';
    $p.code = -> $v { $n = $v };
    $p.code.(7);
    is $n, 7, 'an & attribute takes a block';
    throws-like { $p.code = 5 }, X::TypeCheck::Assignment, 'and refuses a number';
}

{
    my $p = P.new;
    my @a = 1, 2;
    $p.any = @a;
    @a.push(3);
    is $p.any.elems, 3, 'an array in a $ attribute is shared';
    my @e;
    $p.list = 1, 2;
    my $held := $p.list;
    $p.list = @e;
    is $held.elems, 0, 'an empty array empties an @ attribute in place';
    @e.push(1);
    is $p.list.elems, 0, 'without sharing it';
    my $l = (1, 2);
    $p.any = $l;
    is $p.any.elems, 2, 'a list from a variable';
}

{
    sub f($o, $v) { $o.any = $v }
    my $p = P.new;
    f($p, $_) for 1 .. 5;
    is $p.any, 5, 'a parameter is stored';
}
