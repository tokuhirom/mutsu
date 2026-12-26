use v6;
use Test;

# Leftovers of a comparison of the operators with Rakudo (#24535).

plan 7;

subtest 'a triangle reduction with notandthen ends at the first defined value' => {
    plan 5;
    is-deeply ([\notandthen] 1, 2, 3).List, (1,), 'defined at once';
    is-deeply ([\notandthen] Int, 2, 3).List, (Int, 2), 'defined second';
    is-deeply ([\notandthen] Int, Str, 3).List, (Int, Str, 3), 'defined last';
    is-deeply ([\andthen] 1, 2, 3).List, (1, 2, 3), 'andthen goes on';
    is-deeply ([\==] ()).List, (True,), 'a comparison of nothing';
}

subtest 'a slice of one value' => {
    plan 13;
    my $one = 5;
    is $one[0, 1].map({ $_ // 'none' }), (5, 'none'), 'a list of places holds a Failure';
    is-deeply $one[0 ^..*], (), 'an endless range that starts past the end';
    is-deeply 5[0, 0], (5, 5), 'the one place twice';
    is-deeply $one[0 ..^ *], (5,), 'an endless range without its end';
    throws-like { 5[^2] }, X::OutOfRange, got => 1;
    throws-like { 5[0..3] }, X::OutOfRange, got => 1;
    throws-like { 5[2..3] }, X::OutOfRange, got => 2;
    throws-like { %(a => 1)[^2] }, X::OutOfRange, got => 1;
    is-deeply 5[0..*], (5,), 'an endless range stops at the end';
    is-deeply 5[^1], (5,), 'a range of the one place';
    is-deeply 5[^0], (), 'an empty range';
    throws-like { 5[^2]:k }, X::OutOfRange, got => 1;
    is-deeply 5[^2]:exists, (True, False), ':exists asks only';
}

subtest 'an allomorph is a list of one value' => {
    plan 10;
    is-deeply <42>[0], <42>, 'the value';
    is-deeply <42>[*], (<42>,), 'all of it';
    is-deeply <42>[0]:k, 0, ':k';
    is-deeply <42>[0]:kv, (0, <42>), ':kv';
    is-deeply <42>[1]:k, (), ':k of a missing place';
    is-deeply <42>[0;0], <42>, 'two dimensions';
    isa-ok <42>[1], Failure, 'a place out of range';
    isa-ok <42>[0;1], Failure, 'out of range in the second dimension';
    throws-like { <42>[^2] }, X::OutOfRange, got => 1;
    is-deeply <42>[^1], (<42>,), 'a range';
}

subtest 'an allomorph has no keys' => {
    plan 3;
    throws-like { <42>{0}.sink }, Exception, message => /'IntStr does not support associative'/;
    throws-like { <42>{1}.sink }, Exception, message => /'IntStr does not support associative'/;
    is <42>{0, 1}.elems, 2, 'one Failure for each key';
}

subtest 'a role mixed into a value keeps its subscripts' => {
    plan 2;
    my role Doubled { method AT-POS($i) { $i * 2 } }
    is (5 but Doubled)[4], 8, 'the AT-POS of the role';
    is (<42> but Doubled)[4], 8, 'also over an allomorph';
}

subtest 'integer negation of no integer' => {
    plan 4;
    throws-like { (+^NaN).sink }, Exception;
    throws-like { (+^Inf).sink }, Exception;
    throws-like { (+^"NaN").sink }, Exception;
    is +^"3", -4, 'a string with a number';
}

subtest 'the range up to an enum value' => {
    plan 2;
    is (^True).raku, '^True', 'of True';
    is (^Less).raku, '^Less', 'of an Order';
}
