use Test;

# A key subscript of a value that is not Associative never addresses an
# element: each key answers a Failure naming the type, `:exists` answers False,
# and `:delete` refuses (#23084).

plan 17;

sub refused($got, $type, $desc) {
    is (try { $got.sink; Nil } // $!.message), "Type $type does not support associative indexing.", $desc;
}

refused (1..3)<a>, 'Range', 'one key of a Range';
refused (1..*)<a>, 'Range', '... of an endless one';
refused 5<a>, 'Int', '... of an Int';
refused (sub { 1 })<a>, 'Sub', '... of a Sub';
refused (/a/)<a>, 'Regex', '... of a Regex';
refused (1, 2){1}, 'List', 'an integer key does not read an element';

refused 5{"a";"b"}[0], 'Int', 'several dimensions of an Int';
refused (sub { 1 })<a b>[1], 'Sub', 'a slice of a Sub';
refused (/a/)<a b>[0], 'Regex', 'a slice of a Regex';
is 5<a b>.elems, 2, 'a slice answers once per key';

is-deeply (1, 2)<a b>:exists, (False, False), ':exists of a List slice';
is-deeply 5<a b>:exists, (False, False), ':exists of an Int slice';
is-deeply (1..3)<a>:exists, False, ':exists of one key';
my @a = 1, 2;
is-deeply @a<a b>:exists, (False, False), ':exists of an Array slice';
throws-like { (1..3)<a>:delete }, Exception, message => /'Can not remove values from a Range'/,
    ':delete refuses';

# A Pair reads as a one-pair Hash.
is-deeply (a => 1)<a>, 1, 'a Pair answers its key';
is-deeply (a => 1)<a b>, (1, Nil), '... in a slice too';
