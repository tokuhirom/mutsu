use Test;

# Steps and stores through every view of a SetHash, BagHash or MixHash.
# #23503

plan 44;

# A hyper step changes the original and gives the old weights.
{
    my $b = (-5, -5).BagHash;
    my $alias = $b;
    my $old = $b»++;
    is $old{-5}, 2, 'a postfix hyper step gives the old count';
    is $b{-5}, 3, 'and steps the original';
    is $alias{-5}, 3, 'in place';
    is $b.keys.head.WHAT, Int, 'whose element stays what it is';
    $b»-- for ^3;
    is $b.elems, 0, 'a count that comes to zero is gone';
}
{
    my $m = (a => 0.5).MixHash;
    $m»--;
    is $m<a>, -0.5, 'a weight goes below zero';
    $m<a> = -1;
    is (++«$m).elems, 0, 'and a prefix step to zero drops the element';
    my $s = <a b>.SetHash;
    is (++«$s).elems, 2, 'a step up keeps the elements of a SetHash';
    $s»--;
    is $s.elems, 0, 'a step down takes them out';
}
sub step-it($h) { $h»++ }
my $stepped = <a>.BagHash;
step-it($stepped);
is $stepped<a>, 2, 'a step in a routine reaches the caller\'s object';
throws-like { bag("a")»++ }, X::Multi::NoMatch, 'a Bag has no count to step';
throws-like { my $b = bag("a"); --«$b }, X::Multi::NoMatch, 'nor for a prefix step';

# Each view is a view of the weights.
{
    my $b = <a a b>.BagHash;
    .value = 5 for $b.pairs;
    is $b.total, 10, 'through .pairs';
    $_ = 4 for $b.values;
    is $b.total, 8, 'through .values';
    for $b.kv -> $k, \v { v = 3 }
    is $b.total, 6, 'through .kv with a read-only key';
    for $b.kv -> \k, $v is rw { $v = 2 }
    is $b.total, 4, 'through .kv with a writable count';
    $_-- for $b.values;
    is $b.total, 2, 'a step through .values';
    .value = 0 for $b.pairs;
    is $b.elems, 0, 'a zero takes the element out';
}
sub put(\v) { v = 4 }
{
    my $b = <a>.BagHash;
    put(.value) for $b.pairs;
    is $b<a>, 4, 'the value of a pair is a container for a routine';
    $b<a> = 1;
    for $b.pairs { my $r := .value; $r = 3 }
    is $b<a>, 3, 'and for a binding';
}
{
    my $s = <a>.SetHash;
    .value = -1 for $s.pairs;
    is $s.raku, 'SetHash.new("a")', 'a negative value keeps an element of a SetHash';
    my $b = <a>.BagHash;
    .value = -1 for $b.pairs;
    is $b.elems, 0, 'takes one out of a BagHash';
    my $m = <a>.MixHash;
    .value = -1 for $m.pairs;
    is $m<a>, -1, 'and is a weight in a MixHash';
}
for BagHash, MixHash -> \T {
    my $h = <a>."{T.^name}"();
    throws-like { $h<a> = "x" }, X::Str::Numeric, "text is no weight for a {T.^name}";
    throws-like { .value = "x" for $h.pairs }, X::Str::Numeric, '... through a pair';
    is $h<a>, 1, '... and the weight stays';
}

# A variable that holds the type object comes to hold one.
sub up($h is rw)   { $h<k>++ }
sub down($h is rw) { --$h<k> }
sub set-it($h is rw, $v) { $h<k> = $v }
{
    my $s = SetHash;
    is-deeply up($s), False, 'a step on a SetHash gives a Bool';
    is $s.raku, 'SetHash.new("k")', 'and the caller has a SetHash';
    my $b = BagHash;
    is-deeply up($b), 0, 'on a BagHash a count';
    is $b.raku, '("k"=>1).BagHash', 'and the caller has a BagHash';
    my $m = MixHash;
    is-deeply down($m), -1, 'a step down on a MixHash gives the new weight';
    is $m<k>, -1, 'and the caller has it';
    my $t = SetHash;
    is-deeply set-it($t, 2), True, 'a store in a SetHash gives a Bool';
    is $t.elems, 1, 'and the caller has the element';
}

# grab and grabpairs.
{
    my $b = <a a>.BagHash;
    is $b.grab, 'a', 'grab gives one element';
    is $b<a>, 1, 'and takes just that one out';
    is $b.grabpairs.raku, ':a(1)', 'grabpairs gives a pair';
    is $b.elems, 0, 'and takes it out';
    is <a>.SetHash.grab(3).elems, 1, 'no more than there are';
}

# Counting into one.
{
    my $b = BagHash.new;
    (1, 2, 3).classify({ $_ %% 2 ?? "even" !! "odd" }, :into($b));
    is $b<odd>, 2, 'classify counts into a BagHash';
    is $b<even>, 1, 'each class';
}
