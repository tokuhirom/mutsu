# `keys(%h)`, `elems(@a)` and their like call the method on their collection,
# and a site that has done so takes the method's row directly. The answers, and
# what they share with the collection, stay the same.
use Test;

plan 23;

my @a = 3, 1, 2;
my %h = a => 1;
sub each-of(@l, %m) {
    (elems(@l), end(@l), keys(@l), values(@l), kv(@l), pairs(@l), reverse(@l),
     elems(%m), keys(%m), values(%m), kv(%m), pairs(%m)).raku
}
my $expected = '(3, 2, (0, 1, 2).Seq, (3, 1, 2).Seq, (0, 3, 1, 1, 2, 2).Seq, (0 => 3, 1 => 1, 2 => 2).Seq, (2, 1, 3).Seq, 1, ("a",).Seq, (1,).Seq, ("a", 1).Seq, (:a(1),).Seq)';
is each-of(@a, %h), $expected, "each routine, call $_" for 1, 2;
each-of(@a, %h) for ^300;
is each-of(@a, %h), $expected, 'and in a compiled body';

for ^3 {
    my @v = 1, 2, 3;
    $_++ for values(@v);
    is @v, (2, 3, 4), 'the items of values are the containers';
}
for ^3 {
    my %v = a => 1;
    $_++ for values(%v);
    is %v<a>, 2, 'also those of a hash';
}

sub rev($l) { reverse($l).raku }
rev([1, 2]) for ^3;
is rev($[1, 2]), $[1, 2].&{ reverse($_).raku }, 'an itemized array';
is rev((1, 2).List), '(2, 1).Seq', 'a List';
is rev(1 .. 3), '(3, 2, 1).Seq', 'a Range';
sub n-rev { my int @n = 1, 2; reverse(@n).join(' ') }
is n-rev(), '2 1', 'a native array' for ^2;

my %t{Int} = 1 => 'x';
sub k(%m) { keys(%m).head.WHAT.^name }
is k({ :1a }), 'Str', 'a Str key';
is k(%t), 'Int', 'an Int key';
is k({ :1a }), 'Str', 'a Str key again';

my @empty;
is elems(@empty), 0, 'no items' for ^2;
is end(@empty), -1, 'and no last one';
is keys(%h).elems, 1, 'a Seq read by a method';

{
    my sub keys(%m) { 'mine' }
    is keys(%h), 'mine', 'a lexical routine of the same name';
}
class C is Hash { method keys { ('own',) } }
my $c = C.new;
sub kk(\m) { keys(m).join }
kk(%h) for ^3;
is kk($c), 'own', 'a subclass with a method of its own';
