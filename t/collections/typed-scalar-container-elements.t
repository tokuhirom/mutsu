use Test;

# Holes and refusals of an array or hash held by a typed scalar, and the item a
# `.=` or an assignment leaves (#25249).

plan 24;

my Array $a = [3, 1, 2];
$a[5] = 9;
is $a.gist, '[3 1 2 (Any) (Any) 9]', 'the holes of an array in an Array-typed scalar are Any';
$a[0]:delete;
is $a[0].^name, 'Any', 'a deleted element is Any';
$a[1] = Nil;
is $a[1].^name, 'Any', 'Nil makes an element Any';
$a[4]++;
is $a[4], 1, 'an increment fills a hole';
is $a.of.^name, 'Mu', 'the array has no element type of its own';

my Hash $h = { a => 1 };
$h<a>:delete;
is $h<a>.^name, 'Any', 'a missing key of a hash in a Hash-typed scalar is Any';
$h<b> = Nil;
is $h<b>.^name, 'Any', 'Nil makes a value Any';

my Int @typed;
@typed[2] = 5;
is @typed[0].^name, 'Int', 'the holes of a typed array keep its type';

{
    my @o = [3, 1, 2],;
    @o[0] .= push(3);
    my @b = @o[0];
    is @b.elems, 1, '.= push leaves the element an item';
    is @o[0].elems, 4, '... which has the value';
    @o[0] .= append(4, 5);
    @b = @o[0];
    is @b.elems, 1, '.= append too';
    my %o = a => [3, 1, 2];
    %o<a> .= unshift(3);
    @b = %o<a>;
    is @b.elems, 1, '.= unshift of a value of a hash too';
}

{
    my \list = [3, 1, 2];
    my $r = (list = 5, 6);
    my @b = $r;
    is @b.elems, 1, 'the value of an assignment to a sigilless array is an item in a scalar';
    $r = (list .= sort);
    @b = $r;
    is @b.elems, 1, '... of a .= too';
}

{
    my @o = { a => 1 },;
    throws-like { @o[0]{*} = 7 }, Exception, message => /'Cannot assign to *'/,
        '{*} = of an element is refused';
    is @o[0].keys.join(','), 'a', '... and stores nothing';
    my %o = a => { b => 1 };
    throws-like { %o<a>{*} = 7 }, Exception, message => /'Cannot assign to *'/,
        '{*} = of a value is refused';
    is %o<a>.keys.join(','), 'b', '... and stores nothing';
}

{
    my %b is BagHash = <a b b>;
    %b.values».++;
    is %b.sort.gist, '(a => 2 b => 3)', '».++ writes the weights of a BagHash';
    %b.values».--;
    is %b.sort.gist, '(a => 1 b => 2)', '».-- too';
    my $s = SetHash.new(<a b>);
    $s.values».--;
    is $s.elems, 0, '».-- empties a SetHash';
    my %m is MixHash = a => 1.5;
    %m.values».++;
    is %m<a>, 2.5, '».++ writes the weights of a MixHash';
    my $frozen = <a b b>.Bag;
    try $frozen.values».++;
    ok $!, 'the weights of a Bag are refused';
    is $frozen<b>, 2, '... and stay';
}
