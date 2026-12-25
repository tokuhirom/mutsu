use Test;

# `is array[int]` on an `@` variable and `is Hash[Int, Str]` on a `%` variable
# type the variable (#23813).

plan 15;

my @a is array[int] = 1, 2;
is @a.^name, 'array[int]', 'the type';
is-deeply @a.List, (1, 2), 'the initializer';
@a.push(3);
is-deeply @a.List, (1, 2, 3), 'push';
dies-ok { @a.push("x") }, 'push of another type';
@a = 7, 8;
is-deeply @a.List, (7, 8), 'a whole assignment';
my int @same = 7, 8;
is-deeply @a, @same, 'the same as a native array';
my @s is array[str] = <a b>;
is @s.raku, 'array[str].new("a", "b")', 'strings';
my @n is array[num];
@n[1] = 2e0;
is-deeply @n.List, (0e0, 2e0), 'no initializer';
sub inner { @a.push(9); @a.elems }
is inner, 3, 'in a closure';

my %h is Hash[Int] = a => 1;
is %h.^name, 'Hash[Int]', 'a hash with a value type';
is %h<a>, 1, 'its initializer';
dies-ok { %h<b> = "x" }, 'a value of another type';
my %k is Hash[Int, Int];
%k{1} = 2;
is %k.^name, 'Hash[Int,Int]', 'a hash with a key type';
is-deeply %k.keys.List, (1,), 'which keeps its keys';
dies-ok { %k<a> = 1 }, 'and refuses another key';
