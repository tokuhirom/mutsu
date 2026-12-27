use Test;

# `:v` on one element answers the value: no container of the element, so a
# store does not reach it, and a list there is no item.

plan 13;

{
    my %h = a => 1;
    my $i = "a";
    (%h{$i}:kv)[1] = 2;
    is %h<a>, 2, 'a store into the :kv of a hash element reaches it';
    throws-like { %h{$i}:v = 3 }, X::Assignment::RO, 'a store into its :v is refused';
    is %h<a>, 2, 'and leaves the element alone';
}

{
    my @a = 1, 2;
    my $i = 1;
    my $bound := @a[$i];
    dies-ok { @a[$i]:v = 3 }, 'the same for an array element';
    is-deeply @a, [1, 2], 'and the array keeps its elements';
    my \value = @a[$i]:v;
    $bound = 9;
    is value, 2, 'the :v answered before does not follow the element';
}

{
    my @a = [1, 2], 3;
    my @x = @a[0]:v;
    is-deeply @x, [1, 2], 'an array in the :v of an element is no item';
    is (@a[0]:v).raku, '[1, 2]', 'and its .raku has no $';
    is (@a[0]:kv).raku, '(0, $[1, 2])', 'in the :kv it is one';
}

{
    my %h = a => [1, 2], b => { c => 1 };
    my $n = 0;
    $n++ for %h<a>:v;
    is $n, 2, 'for takes the elements of the :v of a hash element';
    my %x = %h<b>:v;
    is-deeply %x, { c => 1 }, 'a hash there fills a hash';
    (%h<a>:v).push(3);
    is-deeply %h<a>, [1, 2, 3], 'the array is still the one in the hash';
    is (%h<a b>:v).elems, 2, 'a slice keeps its values apart';
}
