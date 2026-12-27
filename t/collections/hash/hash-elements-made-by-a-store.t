use Test;

# `//=` and `||=` store only when they do not keep the variable, a push to a
# hash of Arrays makes the Array, and `[0]` of a default value.

plan 22;

{
    my %m is Map = a => 1;
    %m //= 5;
    is-deeply %m, Map.new((a => 1)), '//= keeps a Map';
    %m ||= (b => 2);
    is-deeply %m, Map.new((a => 1)), '||= too';
    my @l is List = 1, 2;
    @l ||= 5;
    is-deeply @l, (1, 2), '||= keeps a List';
    my %s is Set = <a b>;
    %s //= 5;
    is %s.elems, 2, '//= keeps a Set';
}
{
    my @a;
    (@a ||= (1, 2))[0] = 7;
    is-deeply @a, [7, 2], '||= stores into an empty array and answers it';
    @a ||= (3,);
    is-deeply @a, [7, 2], 'and keeps a filled one';
    @a &&= (3, 4);
    is-deeply @a, [3, 4], '&&= replaces a filled one';
    my %h;
    (%h ||= (a => 1))<b> = 2;
    is-deeply %h, { a => 1, b => 2 }, '||= of a hash';
    sub kept(%h) { %h ||= (a => 1); %h }
    is-deeply kept({ b => 1 }), { b => 1 }, 'a parameter that is kept';
}
{
    my Array %h;
    %h.push("a" => 5, "a" => 6);
    is-deeply %h<a>, [5, 6], '.push to a hash of Arrays makes the Array';
    %h.push("b" => [5]);
    is-deeply %h<b>, [[5],], 'an Array is one element of it';
    %h.append("c" => [5, 6]);
    is-deeply %h<c>, [5, 6], '.append takes its elements';
    my Array[Int] %t;
    %t.push("b" => 5);
    is %t<b>.^name, 'Array[Int]', 'a typed Array';
    throws-like { %t.push("c" => "x") }, X::TypeCheck::Assignment, 'which checks the element';
    my Int %i;
    throws-like { %i.push("a" => 1, "a" => 2) }, X::TypeCheck, 'a hash of Ints takes no Array';
}
{
    my %h is default(7);
    %h<c>[0] = 1;
    is-deeply %h<c>, 1, '%h<c>[0] = 1 of a default value stores the element';
    is %h<d>, 7, 'and leaves the default alone';
    %h<e>[0]++;
    is %h<e>, 8, '%h<e>[0]++';
    throws-like { %h<f>[1] = 1 }, X::OutOfRange, 'there is no element 1';
    my @a is default(7);
    @a[1][0] = 1;
    is @a.raku, '[7, 1]', 'the same of an array';
}
{
    class M is Map { method b { self.BIND-KEY("a", 1) } }
    throws-like { M.new.b }, X::Bind, 'BIND-KEY of a Map subclass';
    is M.new((a => 1))<a>, 1, 'which reads';
}
