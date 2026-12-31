use Test;

# A term parameter (`\h`) given an Array or a Hash is that aggregate itself, in
# whatever signature it stands: `where`, `*%`, `$?` and `:$z` beside it change
# nothing (#25878).

my @a = 1, 2, 3;
my %h = a => 1, b => 2;

sub plain(\h)               { (h, 9).flat.elems }
sub with-where(\h where True) { (h, 9).flat.elems }
sub with-named(\h, *%)      { (h, 9).flat.elems }
sub with-optional(\h, $?)   { (h, 9).flat.elems }
sub with-both(\h where True, *%) { (h, 9).flat.elems }
sub with-named-param(\h, :$z) { (h, 9).flat.elems }
for &plain, &with-where, &with-named, &with-optional, &with-both, &with-named-param -> &f {
    is f(@a), 4, "{&f.name}: an Array in a list flattens";
    is f(%h), 3, "{&f.name}: so does a Hash";
    is f([1, 2]), 3, "{&f.name}: and an Array of no variable";
    is f($[1, 2]), 2, "{&f.name}: an item stays one";
}

sub capture(\h, *%) { \(h).raku }
is capture(@a), '\([1, 2, 3])', 'a capture holds the Array';
sub list-raku(\h where True) { (h, 1).raku }
is list-raku(@a), '([1, 2, 3], 1)', 'and so does a List';

{
    my $s = 5;
    sub writes(\h where True, *%) { (h, 1)[0] = 7 }
    writes($s);
    is $s, 7, 'a scalar in the list is still the container';
    my $l = [1, 2];
    is with-both($l), 2, 'an Array in a scalar is one item';
}

{
    my constant %m = Map.new((k => 1));
    sub over(\h, *%) { h = 5 }
    dies-ok { over(%m) }, 'a Map cannot be assigned to through the term';
}

# The caller's variable bound to another aggregate while the parameter holds
# the first one.
{
    my @x = 1, 2;
    my @y = 3, 4, 5;
    sub bind(\h, *%) { @x := @y; h.push(9); h.elems }
    is bind(@x), 3, 'the parameter keeps its Array';
    is-deeply @x, [3, 4, 5], 'the variable is bound to the other one';
    is-deeply @y, [3, 4, 5], 'which is left as it was';
    my %x = a => 1;
    my %y = b => 2;
    sub bind-hash(\h where True) { %x := %y; h.elems }
    is bind-hash(%x), 1, 'the same with a Hash';
    is-deeply %y, {b => 2}, 'whose other one is left as it was';
    my @p = 1, 2;
    my @q = 3, 4, 5;
    sub inner(\g, *%) { @p := @q; g.elems }
    sub outer(\h, *%) { inner(h) }
    is outer(@p), 2, 'handed on to another sub';
    is-deeply @q, [3, 4, 5], 'nothing is written back';
}

{
    my @x = 1, 2;
    sub assign(\h, *%) { h = 7, 8, 9; @x.elems }
    is assign(@x), 3, 'an assignment to the term reaches the variable';
    sub grow(\h, *%) { h.push(1); h[5] = 2 }
    grow(@x);
    is @x.elems, 6, 'and so do a push and an element';
}

done-testing;
