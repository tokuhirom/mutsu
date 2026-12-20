use Test;

# A 0-argument built-in call on a List/Array held in a scalar answers from
# the call site's memoized row (vm_list_row_front), and a placeholder block
# calling one on its parameters runs as a light closure (ADR-22739).

plan 12;

{
    my $l = (1, 2, 3);
    my @got;
    @got.push($l.tail) for ^3;
    is-deeply @got, [3, 3, 3], 'tail of a List in a scalar, repeated';
    my $e = 0;
    $e += $l.elems for ^3;
    is $e, 9, 'elems of a List in a scalar, repeated';
}

{
    my int @n = 3, 1, 2;
    my $y = @n;
    my @names;
    @names.push($y.sort.^name) for ^3;
    is-deeply @names, ['array[int]' xx 3], 'a native array keeps its type through sort';
}

{
    my &source = { $^a.tail <=> $^b.tail };
    my $less = -> Mu $x, Mu $y --> Bool:D { &source($x, $y) === Less };
    my $n = 0;
    for ^300 { $n++ if $less((1, $_), (2, 150)) }
    is $n, 150, 'placeholder comparator on list tails';
    is source((1, 5), (2, 5)), Same, 'equal tails compare Same';
    is source([1, 9], [2, 5]), More, 'Array arguments';
}

{
    # The receiver changes shape after the site settled.
    my &last = { $^a.tail };
    my @r;
    @r.push(last((1, 2))) for ^250;
    is @r.elems, 250, 'warm light calls';
    is last('abc'), 'abc', 'a Str receiver after lists';
    is last((4, 5).Seq), 5, 'a Seq receiver after lists';
    is last([]), Nil, 'an empty Array';
}

{
    # A user method augmenting List must win after the site settled.
    my &h = { $^a.head };
    my $s = 0;
    $s += h((7, 8)) for ^250;
    is $s, 1750, 'head of lists';
    my class L is List { method head { 42 } }
    is h(L.new(1, 2)), 42, 'a List subclass overriding head';
}
