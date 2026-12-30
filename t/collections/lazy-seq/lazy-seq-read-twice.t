use v6;
use Test;

# A lazy Seq has one iterator, as any other Seq: the first call that iterates
# it takes the iterator, and a later read throws X::Seq::Consumed, unless the
# Seq keeps its elements (.cache, or a read that goes through the cache).

plan 69;

sub mapped { (1..*).map(* + 1) }

{
    my $s = mapped;
    is $s.head(2), (2, 3), 'the first call iterates a lazy Seq';
    throws-like { $s.head(2) }, X::Seq::Consumed, 'the second one finds it consumed';
    throws-like { $s[0] }, X::Seq::Consumed, 'so does a subscript';
}
for 'lazy'     => { (1..4).lazy },
    'a sequence' => { 1, 2 ... * },
    'xx *'     => { 1 xx * },
    'batch'    => { (1..*).batch(2) },
    'produce'  => { [\+] 1..* },
    'values of a lazy array' => { my @m = lazy 1..4; @m.values },
    'pairs of a lazy array'  => { my @m = lazy 1..4; @m.pairs },
    'map of a lazy array'    => { my @m = lazy 1..4; @m.map(* + 1) } {
    my $s = .value.();
    $s.head;
    throws-like { $s.head }, X::Seq::Consumed, .key;
}
{
    my $s = (1..4).lazy;
    $s.List;
    throws-like { $s.List }, X::Seq::Consumed, '.List takes the iterator';
}
{
    my $s = (1..4).lazy;
    $s.iterator;
    throws-like { $s.iterator }, X::Seq::Consumed, '.iterator takes it';
}
{
    my $s = mapped;
    my $t = $s;
    $s.head;
    throws-like { $t.head }, X::Seq::Consumed, 'two variables hold the same Seq';
}
{
    my %h = a => mapped;
    %h<a>.head;
    throws-like { %h<a>.head }, X::Seq::Consumed, 'a Seq held in a Hash';
}
{
    sub twice($s) { $s.head; $s.head }
    throws-like { twice(mapped) }, X::Seq::Consumed, 'a Seq held by a parameter';
}

# Reads that keep the elements
{
    my $s = mapped;
    is $s[0], 2, 'a subscript reads through the cache';
    is $s.head, 2, 'so the Seq can be iterated';
    is $s.head, 2, 'and once more';
}
{
    my $s = mapped;
    my $c = $s.cache;
    is $s.head, 2, '.cache keeps the elements';
    is $s.head(2), (2, 3), 'for the Seq';
    is $c.head(3), (2, 3, 4), 'and for its own answer';
}
{
    my $s = mapped.list;
    $s.head;
    is $s.head, 2, 'a lazy List is read as often as one likes';
}
{
    my @a = mapped;
    @a.head;
    is @a.head, 2, 'and so is a lazy Array';
}

# Loops and operands
{
    my $s := mapped;
    for $s { last }
    throws-like { for $s { last } }, X::Seq::Consumed, 'a loop takes the iterator';
}
{
    my $s = mapped;
    for $s<> { last }
    throws-like { $s.head }, X::Seq::Consumed, 'a loop over $s<> does too';
}
{
    my $s = mapped;
    my @l = 0, |$s;
    throws-like { my @m = 0, |$s }, X::Seq::Consumed, '|$s takes the iterator';
}
{
    my $s := mapped;
    is ($s Z+ 1, 2), (3, 5), 'Z reads a lazy Seq';
    throws-like { ($s Z+ 1, 2).elems }, X::Seq::Consumed, 'once';
}
{
    my $s := mapped;
    is ($s X+ 1).head, 3, 'X reads a lazy Seq';
    throws-like { ($s X+ 1).head }, X::Seq::Consumed, 'once';
}
{
    my $s := mapped;
    is zip($s, (1, 2)).head, (2, 1), 'zip reads a lazy Seq';
    throws-like { zip($s, (1, 2)).head }, X::Seq::Consumed, 'once';
}
{
    my $s = mapped;
    is flat($s<>).head, 2, 'flat reads a lazy Seq';
    throws-like { flat($s<>).head }, X::Seq::Consumed, 'once';
}
is (mapped() xx 2).map(*.head), (2, 2), 'each repetition of xx can be read';

# Assignments
{
    my $s = mapped;
    my @a = $s;
    is @a.elems, 1, 'a lazy Seq in a $ is one element of an array';
    is @a[0].head, 2, 'which is the Seq';
}
{
    my $s = mapped;
    my @a = $s<>;
    is @a[1], 3, '$s<> gives its elements';
    throws-like { my @b = $s<> }, X::Seq::Consumed, 'once';
}
{
    my $s := mapped;
    my @a = $s;
    is @a[1], 3, 'and so does a Seq bound to the $';
}

# A call that is refused before it reads leaves the iterator
for 'min', 'max(*.abs)', 'minmax', 'classify({ $_ })', 'head(1, 2, 3)', 'map', 'grep(1, 2)',
    'first(1, 2, 3)', 'batch', 'kv(1)', 'unique(1)', 'join(1, 2)', 'rotate(1, 2)' -> $call {
    my $s = (1, 2, 3).lazy;
    EVAL "try \$s.$call";
    is $s.head(2), (1, 2), "a refused .$call leaves a lazy Seq as it was";
}
for 'sort', 'sum', 'join', 'reverse', 'tail' -> $call {
    my $s = (1, 2, 3).lazy;
    try $s."$call"();
    throws-like { $s.head(2) }, X::Seq::Consumed, ".$call refuses with the iterator in hand";
}
{
    my $s = (1, 2, 3).lazy;
    $s.head;
    throws-like { $s.nosuch }, X::Method::NotFound, 'a method that a Seq does not have';
}

# A test of a lazy Seq reads nothing
for '(1..*).map(* + 1)', '(1..* Z 2..*)', '(1..*).kv' -> $seq {
    my $s := EVAL $seq;
    is ($s and 5), 5, "$seq and 5";
    is ($s && 5), 5, "$seq && 5";
    ok $s.head.defined, 'and it can be read after that';
}
