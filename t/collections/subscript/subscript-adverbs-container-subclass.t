use Test;

# Subscripts of instances of classes that inherit from Hash, Array and Map,
# and indexes that are an Int by their type (#24471).

class HH is Hash { }
class AA is Array { }
class MM is Map { }

subtest 'is Hash' => {
    my $h = HH.new;
    $h<a> = 1;
    $h<b> = 2;
    is-deeply $h<a>:p, (a => 1), ':p';
    is-deeply $h<a>:kv, ("a", 1), ':kv';
    is-deeply $h<a>:k, 'a', ':k';
    is-deeply $h<a>:v, 1, ':v';
    is-deeply ($h<z>:p), (), ':p of a missing key';
    is-deeply $h<a b z>:kv, ("a", 1, "b", 2), ':kv of a slice';
    is-deeply $h<a z>:!p, (a => 1, z => Any), ':!p keeps the missing key';
    is-deeply $h{*}:k.sort.List, <a b>, 'k of a whatever slice';
    is-deeply $h{*}.sort.List, (1, 2), 'a whatever slice';
    is-deeply $h<a z>:exists:kv, ("a", True), ':exists:kv';
    ($h<a>:p).value = 5;
    is $h<a>, 5, 'the value of the pair is the element';
    is-deeply $h<a>:delete:p, (a => 5), ':delete:p answers the pair';
    is-deeply $h.keys.List, ('b',), '... and deletes';
    $h<c d> = 1;
    is-deeply $h<d>, Any, 'a slice with too few values';
}

subtest 'a Hash in an instance' => {
    my $h = HH.new;
    $h<a> = {b => 1};
    is-deeply $h<a><b>:p, (b => 1), ':p';
    is-deeply $h<a><b>:delete:k, 'b', ':delete:k';
    is $h<a>.elems, 0, '... deletes';
}

subtest 'is Array' => {
    my $a = AA.new(4, 5, 6);
    is-deeply $a[1]:p, (1 => 5), ':p';
    is-deeply $a[0, 1, 9]:kv, (0, 4, 1, 5), ':kv';
    is-deeply $a[*]:k, (0, 1, 2), ':k';
    is-deeply $a[1]:delete:p, (1 => 5), ':delete:p';
    is-deeply $a[1]:exists, False, '... deletes';
}

subtest 'is Map' => {
    my $m = MM.new((a => 1));
    is-deeply $m<a>:p, (a => 1), ':p';
    throws-like { ~($m<a>:delete:p) }, Exception, message => /'Can not remove values from a MM'/,
        ':delete';
}

subtest 'typed keys and values' => {
    class HK is Hash[Int, Int] { method seven { self{7} } }
    my $k = HK.new;
    $k{7} = 1;
    is $k{7}, 1, 'a key is found';
    is $k.seven, 1, '... in a method of the class';
    is-deeply $k{7}:p, (7 => 1), ':p';
    $k{7}++;
    is $k{7}, 2, '++';
    class HV is Hash[Int] { }
    my $v = HV.new;
    $v<a b> = 1;
    is-deeply $v<b>, Int, 'a slice with too few values';
}

subtest 'a class with subscript methods of its own' => {
    class Own is Hash { method AT-KEY($k) { "at-$k" } }
    my $h = Own.new;
    $h<a> = 1;
    is-deeply $h<a>:v, 'at-a', 'AT-KEY';
    my @deleted;
    class Del is Array { method DELETE-POS($i) { @deleted.push: $i; nextsame } }
    my $a = Del.new(1, 2);
    is-deeply $a[1]:delete:p, (1 => 2), ':delete:p';
    is-deeply @deleted, [1], 'DELETE-POS is called';
    is $a.elems, 1, 'the element is gone';
}

subtest 'indexes that are an Int by type' => {
    enum Place <first second>;
    my role Marked { }
    my @a = 5, 6;
    is @a.AT-POS(True), 6, 'AT-POS(True)';
    is @a.AT-POS(second), 6, 'an enum value';
    is @a.AT-POS(1 but Marked), 6, 'an Int with a role';
    is @a.AT-POS(<1>), 6, 'an allomorph';
    is (5, 6).AT-POS(True), 6, 'List';
    is (5, 6).Seq.AT-POS(True), 6, 'Seq';
    ok (5, 6).Seq.EXISTS-POS(True), 'EXISTS-POS';
    @a.ASSIGN-POS(True, 7);
    is-deeply @a, [5, 7], 'ASSIGN-POS';
    @a.BIND-POS(second, 8);
    is-deeply @a, [5, 8], 'BIND-POS';
    is @a.DELETE-POS(True), 8, 'DELETE-POS';
    is-deeply @a, [5], '... deletes';
    my @endless = 1..*;
    is @endless[True], 2, 'an endless array';
    throws-like { @a.AT-POS(Int) }, Exception, message => "Cannot use 'Int' as an index",
        'a type object';
}

done-testing;
