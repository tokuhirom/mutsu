use Test;

# A hyper operator pairs a list with a list and a hash with a hash; a Pair is
# worked on by its value (#23320).

plan 20;

my $refused = /'can never work reliably: order of keys in ' .* ' is indeterminate'/;

throws-like { (1, 2) »+» %(a => 1) }, Exception, 'a list and a hash', message => $refused;
throws-like { %(a => 1) «+» (1, 2) }, Exception, 'a hash and a list', message => $refused;
throws-like { [1, 2] »+« %(a => 1) }, Exception, 'an array and a hash', message => $refused;
throws-like { (1, 2) »[&infix:<+>]» %(a => 1) }, Exception, 'an operator given as a routine',
    message => $refused;
throws-like { my @a = 1, 2; @a »+=» %(a => 1) }, Exception, 'an assignment', message => $refused;

is-deeply (%(a => 1) »+» 1), %(a => 2), 'a hash and a number';
is-deeply (1 «+« %(a => 1)), %(a => 2), 'a number and a hash';
is-deeply (%(a => 1) »+« %(a => 2)), %(a => 3), 'two hashes';

is-deeply ((a => 1) »+» 1), (a => 2), 'a Pair and a number';
is-deeply (3 «+» (a => 1)), (a => 4), 'a number and a Pair';
is-deeply ((a => 1) »+« (a => 2)), (a => 3), 'two Pairs of one key';
ok ((a => 1) »+« (b => 2)) === Nil, '... of two keys';
is-deeply ((3 => 1) »+» (3 => 5)), (3 => 6), 'a key that is no string';
is-deeply ((a => (1, 2)) »+» 1), (a => (2, 3)), 'a Pair that holds a list';
is-deeply (((a => 1), (b => 2)) »+» 1), ((a => 2), (b => 3)), 'a list of Pairs';
is-deeply (((a => 1),) »+» ((a => 5),)), ((a => 6),), 'two lists of Pairs';


is-deeply ((1, 2) »+« (3, 4)), (4, 6), 'two lists';
is-deeply ([1, 2] »+» 1), [2, 3], 'an array and a number';
is-deeply (%(a => (1, 2)) »+» 1), %(a => (2, 3)), 'a hash that holds a list';
is-deeply (((1, 2), 3) »+» 1), ((2, 3), 4), 'a nested list';
