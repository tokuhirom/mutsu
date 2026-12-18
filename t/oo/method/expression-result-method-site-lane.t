use Test;

# A built-in method called on an expression result (an accessor's Hash or
# Array, a sub's return value) answers as it does on a variable.

plan 16;

class T {
    has %.children;
    has @.list;
    method kids { %!children }
}
sub lst { [3, 1, 2] }

my $t = T.new(children => { a => 1, b => 2, c => 3 }, list => [1, 2, 3]);

is $t.children.elems, 3, 'elems of an accessor Hash';
is $t.list.elems, 3, 'elems of an accessor Array';
is $t.kids.elems, 3, 'elems of a Hash a method returns';
is $t.children.keys.sort.join(','), 'a,b,c', 'keys of an accessor Hash';
is $t.list.end, 2, 'end of an accessor Array';
is lst().sort.join(','), '1,2,3', 'sort of an Array a sub returns';

$t.list.push: 4;
is $t.list.join(','), '1,2,3,4', 'push on an accessor Array changes the attribute';
$t.children.push: (d => 4);
is $t.children.elems, 4, 'push on an accessor Hash changes the attribute';

my $n = 0;
for $t.children.keys { $n++ }
is $n, 4, 'for over keys of an accessor Hash';

class Counted is Hash {
    method elems { 42 }
}
class H { has $.h }
is H.new(h => Counted.new).h.elems, 42, 'a Hash subclass overriding elems is not bypassed';

my %lazyish = a => (1..3).map(* + 1);
is %lazyish.values.map(*.join(',')).join, '2,3,4', 'values of a Hash holding a Seq';

is (1, 2, 3).list.sum, 6, 'sum of a List result';
is [1, 2].Array.reverse.join(','), '2,1', 'reverse of an Array result';

my @a = 1, 2;
role R { method elems { 99 } }
is (@a but R).elems, 99, 'a mixin overriding elems is not bypassed';

{
    my $h = { x => 1 };
    is ($h<x>:exists ?? 'y' !! 'n'), 'y', 'exists on an itemized Hash';
}

is T.new.children.elems, 0, 'elems of an empty accessor Hash';
