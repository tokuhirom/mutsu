use Test;

# `.push` and kin on a Hash or Array an expression produced (an accessor's
# value) answer from the method table's mutating row, through the receiver's
# shared node (#22596).

plan 10;

class Node {
    has %.children;
    has @.list;
    has Int @.ints;
}

my $n = Node.new;
$n.children.push: (a => 1);
$n.children.push: (b => 2);
is-deeply $n.children, {a => 1, b => 2}, 'Hash push of a Pair through an accessor';

$n.children.push: (a => 3);
is-deeply $n.children<a>, [1, 3], 'a repeated key collects its values in an Array';

for ^4 { $n.list.push: $_ }
is-deeply $n.list, [0, 1, 2, 3], 'Array push in a loop writes the attribute';

$n.list.unshift: 'x';
$n.list.append: 9;
$n.list.prepend: 'y';
is-deeply $n.list, ['y', 'x', 0, 1, 2, 3, 9], 'unshift, append and prepend';

is $n.list.push(10).elems, 8, 'push returns the collection itself';

$n.list.push: 1|2;
isa-ok $n.list[*-1], Junction, 'a Junction argument is pushed, not autothreaded';

$n.ints.push: 5;
throws-like { $n.ints.push: 'str' }, X::TypeCheck,
    'a typed Array still checks the pushed value';
is-deeply $n.ints, Array[Int].new(5), 'the refused value is not stored';

class Obj { has $.v }
$n.list.push: Obj.new(v => 7);
is $n.list[*-1].v, 7, 'an instance argument is pushed as is';

my $calls = 0;
Array.^find_method('push').wrap(-> |c { $calls++; callsame });
$n.list.push: 11;
is $calls, 1, 'a wrapped Array.push still runs its wrapper';
