use Test;

# An element of a Buf, a weight of a mutable QuantHash and an element named by
# a multi-dimensional subscript are containers wherever the program asks for
# one (#23213).

plan 9;

subtest 'a Buf element' => {
    plan 13;
    sub set-rw($x is rw) { $x = 9 }
    sub set-raw(\x) { x = 9 }
    my &fresh = { buf8.new(1, 2, 3) };

    my $b = fresh; my $x := $b[0]; $x = 9;
    is-deeply $b, buf8.new(9, 2, 3), ':= names the element';
    $b[0] = 7;
    is $x, 7, 'and reads a later store';
    $x = 257;
    is $b[0], 1, 'a store through it wraps as an element store does';

    $b = fresh; set-rw($b[1]);
    is-deeply $b, buf8.new(1, 9, 3), 'an is rw argument';
    $b = fresh; set-raw($b[1]);
    is-deeply $b, buf8.new(1, 9, 3), 'a sigilless argument';
    $b = fresh; $_ = 9 given $b[0];
    is-deeply $b, buf8.new(9, 2, 3), 'given';
    $b = fresh; for $b[0, 2] { $_ = 9 }
    is-deeply $b, buf8.new(9, 2, 9), 'for over a slice';
    $b = fresh; for $b[0 .. 1] <-> $e { $e++ }
    is-deeply $b, buf8.new(2, 3, 3), 'for over a range slice with an rw parameter';
    $b = fresh; for $b[*] { $_ = 9 }
    is-deeply $b, buf8.new(9, 9, 9), 'for over [*]';
    $b = fresh; ($b[0], $b[1]) = ($b[1], $b[0]);
    is-deeply $b, buf8.new(2, 1, 3), 'a swap';
    $b = fresh; for $b[0], $b[2] { $_ = 9 }
    is-deeply $b, buf8.new(9, 2, 9), 'items of a loop list';
    $b = fresh; { temp $b[0] = 9; is $b[0], 9, 'temp stores' }
    is-deeply $b, buf8.new(1, 2, 3), 'and restores the element';
}

subtest 'a BagHash weight' => {
    plan 14;
    sub set-rw($x is rw) { $x = 9 }
    sub set-raw(\x) { x = 9 }
    my &fresh = { BagHash.new(<a a b>) };

    my $b = fresh; my $x := $b<a>; $x = 5;
    is $b<a>, 5, ':= names the weight';
    $b<a> = 3;
    is $x, 3, 'and reads a later store';
    $x = 0;
    nok $b<a>:exists, 'a zero store removes the key';
    is $x, 0, 'which then reads as 0';
    $x = 2;
    is $b<a>, 2, 'and can be stored again';

    $b = fresh; set-rw($b<a>);
    is $b<a>, 9, 'an is rw argument';
    $b = fresh; set-raw($b<z>);
    is $b<z>, 9, 'a sigilless argument naming a missing key';
    $b = fresh; for $b<a b z> { $_++ }
    is-deeply $b, BagHash.new(<a a a b b z>), 'for over a slice';
    $b = fresh; for $b{*} { $_ = 1 }
    is-deeply $b, BagHash.new(<a b>), 'for over {*}';
    $b = fresh; ($b<a>, $b<b>) = ($b<b>, $b<a>);
    is-deeply $b, BagHash.new(<a b b>), 'a swap';
    $b = fresh; { temp $b<a> = 9; is $b<a>, 9, 'temp stores' }
    is $b<a>, 2, 'and restores the weight';
    my %h = bag => fresh; my $y := %h<bag><a>; $y = 7;
    is %h<bag><a>, 7, 'a weight reached through a Hash';
    my %b is BagHash = a => 2; $_ = 4 for %b<a>;
    is %b<a>, 4, 'a variable declared is BagHash';
}

subtest 'SetHash and MixHash' => {
    plan 5;
    my $s = SetHash.new(<a>);
    my $x := $s<a>; $x = False;
    nok $s<a>, 'storing False removes the element';
    is-deeply $x, False, 'which reads as False';
    for $s<b c> { $_ = True }
    is-deeply $s, SetHash.new(<b c>), 'for over a slice adds';
    my $m = MixHash.new(<a>);
    my $w := $m<a>; $w = 1.5;
    is $m<a>, 1.5, 'a MixHash weight';
    is $w, 1.5, 'and its reference';
}

subtest 'what has no container to replace refuses a bind' => {
    plan 3;
    my $b = buf8.new(1, 2);
    throws-like { $b[0] := 5 }, X::Bind, 'a Buf element';
    is-deeply $b, buf8.new(1, 2), 'and is left alone';
    my $h = BagHash.new(<a>);
    throws-like { $h<a> := 5 }, X::Bind, message => 'Cannot bind to BagHash', 'a BagHash weight';
}

subtest 'a plain read is a value' => {
    plan 4;
    my $b = buf8.new(1, 2);
    my $v = $b[0]; $v = 9;
    is-deeply $b, buf8.new(1, 2), 'a copied Buf element';
    my @l = $b[0], $b[1]; @l[0] = 9;
    is-deeply $b, buf8.new(1, 2), 'an array of them';
    my $h = BagHash.new(<a a>);
    my $w = $h<a>; $w = 9;
    is $h<a>, 2, 'a copied weight';
    is-deeply ($h<a>, $h<z>).sum, 2, 'a list of weights sums';
}

subtest 'a multi-dimensional subscript' => {
    plan 6;
    my &fresh = { my @a[2;2] = (1, 2), (3, 4); @a };
    my @a := fresh; $_ = 9 for @a[0;1];
    is @a[0;1], 9, 'for';
    @a := fresh; $_ = 9 given @a[1;0];
    is @a[1;0], 9, 'given';
    @a := fresh; for (@a[0;0], @a[1;1]) { $_ = 9 }
    is-deeply @a.flat.List, (9, 2, 3, 9), 'items of a list';
    @a := fresh; my $x := @a[0;0]; $x = 9;
    is @a[0;0], 9, ':=';
    my @n = [1, 2], [3, 4]; $_ = 9 for @n[1;1];
    is-deeply @n, [[1, 2], [3, 9]], 'nested arrays';
    my %h = a => { b => 1 }; $_ = 9 for %h{'a'; 'b'};
    is %h<a><b>, 9, 'nested hashes';
}

subtest 'a slice of a scalar-held array' => {
    plan 4;
    my $x = [1, 2, 3]; for $x[0, 1] { $_ = 9 }
    is-deeply $x, [9, 9, 3], 'a list of indices';
    $x = [1, 2, 3]; for $x[1 .. *] <-> $e { $e = 9 }
    is-deeply $x, [1, 9, 9], 'a range with an rw parameter';
    $x = [1, 2, 3]; for ($x[0, 1]) { $_ = 9 }
    is-deeply $x, [9, 9, 3], 'in parentheses';
    my $h = { a => 1, b => 2 }; for $h{*} { $_ = 9 }
    is-deeply $h, { a => 9, b => 9 }, 'all values of a Hash';
}

subtest 'a list item that is a list' => {
    plan 2;
    my @a = 1 .. 3;
    dies-ok { for (@a[0, 1], 5) { $_ = 0 } }, 'a slice among other items is no container';
    is-deeply @a, [1, 2, 3], 'and nothing is stored';
}

subtest 'a multi candidate' => {
    plan 4;
    multi put(Int $x is rw, $v) { $x = $v }
    multi put(Str $x, $v) { die }
    my $b = buf8.new(1, 2); put($b[0], 9);
    is-deeply $b, buf8.new(9, 2), 'takes a Buf element is rw';
    my $h = BagHash.new(<a a>); put($h<a>, 9);
    is $h<a>, 9, 'takes a weight is rw';
    multi get($x) { $h<a> = 1; $x }
    multi get(Str $x is rw) { die }
    is get($h<a>), 9, 'a value parameter keeps the value it was given';
    class C { multi method put(Int $x is rw) { $x = 5 }; multi method put(Str $x) { die } }
    C.put($h<a>);
    is $h<a>, 5, 'a multi method';
}
