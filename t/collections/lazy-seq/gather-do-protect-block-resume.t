use Test;

# A lazy pull of a `gather` suspends at a `take` and resumes there. A `do`
# block that declares something, and the block of a `Lock.protect`, must not
# lose what comes after that `take` (#23764).

plan 32;

# Pull one element, then the rest.
sub pulled(\seq) {
    my @h := seq.cache;
    my $first = @h[0];
    ($first, @h.List)
}

{
    my @h := (gather { for 1..3 -> $i { do { my $k = $i; take $k; take $k * 10 } } }).cache;
    is @h[0], 1, 'do block: the first element';
    is @h[1], 10, 'do block: the second element, of the same block';
    is @h.elems, 6, 'do block: every element is there';
    is-deeply @h.List, (1, 10, 2, 20, 3, 30), 'do block: in order';
}

is-deeply pulled(gather { my $r = do { my $k = 5; take $k; $k++; take $k; $k * 2 }; take $r }),
    (5, (5, 6, 12)), 'the value of the block';
is-deeply pulled(gather { my $r = 10 + do { my $k = 5; take $k; $k++; take $k; $k * 2 }; take $r }),
    (5, (5, 6, 22)), 'the value of a block in the middle of an expression';
is-deeply pulled(gather { my $k = "o"; do { my $k = 5; take $k; take $k + 1 }; take $k }),
    (5, (5, 6, "o")), 'the variable that the block hides comes back';
is-deeply pulled(gather { my $x = 1; do { my $y = 10; take $x; $x++; take $x + $y; $x++ }; take $x }),
    (1, (1, 12, 3)), 'a write to a variable around the block stays';
is-deeply pulled(gather { do { my @a = 1, 2; take 0; @a.push(3); take 9; take @a.elems }; take 7 }),
    (0, (0, 9, 3, 7)), 'an array of the block';
is-deeply pulled(gather { do { my %s; for <a b a> { %s{$_}++; take %s{$_} }; take %s<a> } }),
    (1, (1, 1, 2, 2)), 'a hash of the block, with a loop in it';
is-deeply pulled(gather { do { my $a = 1; do { my $b = 2; take $a; $a++; take $b; take $a + $b }; take $a } }),
    (1, (1, 2, 4, 2)), 'a block in a block';
is-deeply pulled(gather { do { my $a = 1; my &c = { $a++ }; take $a; c(); take $a; c(); take $a } }),
    (1, (1, 2, 3)), 'a closure over a variable of the block';
is-deeply pulled(gather { do { sub g($x) { $x * 2 }; my $a = 1; take g($a); take g(5); take g($a + 1) } }),
    (2, (2, 10, 4)), 'a sub of the block';
is-deeply pulled(gather { do { my Int $a = 1; take $a; try { $a = "x"; CATCH { default { take "bad" } } }; take $a } }),
    (1, (1, "bad", 1)), 'the type of a variable of the block';
is-deeply pulled(gather { do { my \k = 3; take k; try { k = 4; CATCH { default { take "ro" } } }; take k } }),
    (3, (3, "ro", 3)), 'a sigilless name of the block stays read-only';
is-deeply pulled(gather { do { my $*d = 4; sub q { $*d }; take q(); $*d++; take q(); take q() } }),
    (4, (4, 5, 5)), 'a dynamic variable of the block';
is-deeply pulled(gather { for 1..3 -> $i { do { state $s = 10; my $k = $i; take $s++; take $k } } }),
    (10, (10, 1, 10, 2, 10, 3)), 'a state variable of the block';
is-deeply pulled(gather { do { my $k = 1; take $k; LEAVE { take "l" }; take 2 }; take 3 }),
    (1, (1, 2, "l", 3)), 'a LEAVE phaser of the block runs once, at its end';
is-deeply pulled(gather { do { my $k = 3; take $k while $k-- > 0; take "e" } }),
    (2, (2, 1, 0, "e")), 'a while modifier in the block';
is-deeply pulled(gather { for ^2 -> $i { my $r = [$i, do { my $k = $i + 5; take $k; $k++; take $k; $k }]; take $r } }),
    (5, (5, 6, [0, 6], 6, 7, [1, 7])), 'a block in an array literal';
is-deeply pulled(gather { my $s = "x{ my $k = 5; take $k; take $k + 1; $k }y"; take $s }),
    (5, (5, 6, "x5y")), 'a block in a string';
is-deeply pulled(gather { my $s = "a{ take 1; my $k = 2; take $k; $k }b{ my $m = 3; take $m; $m }c"; take $s }),
    (1, (1, 2, 3, "a2b3c")), 'two blocks in a string';

{
    my $l = Lock.new;
    my @h := (gather { for 1..3 -> $i { $l.protect: { take $i; take $i * 10 } } }).cache;
    is @h[0], 1, 'protect: the first element';
    is @h[1], 10, 'protect: the second element, of the same block';
    is @h.elems, 6, 'protect: every element is there';
    is-deeply @h.List, (1, 10, 2, 20, 3, 30), 'protect: in order';

    is-deeply pulled(gather { my $r = $l.protect: { my $q = 5; take 1; $q++; take $q; $q }; take $r }),
        (1, (1, 6, 6)), 'protect: the value of the block';
    is-deeply pulled(gather { $l.protect: { do { my $k = 4; take $k; take $k + 1 } }; take 9 }),
        (4, (4, 5, 9)), 'protect: with a do block in it';

    my @f := (gather { $l.protect: { for ^300 { take $_ } }; take "e" }).cache;
    is (@f[0], @f.elems, @f.tail).join(","), "0,301,e", 'protect: with a for loop in it';
    my @w := (gather { my $n = 0; $l.protect: { while $n < 300 { take $n++ } }; take "e" }).cache;
    is (@w[0], @w.elems, @w.tail).join(","), "0,301,e", 'protect: with a while loop in it';
    my @c := (gather { $l.protect: { loop (my $i = 0; $i < 300; $i++) { take $i } }; take "e" }).cache;
    is (@c[0], @c.elems, @c.tail).join(","), "0,301,e", 'protect: with a C-style loop in it';

    my @i := (gather { for 1..* -> $i { $l.protect: { take $i; take $i * 10 } } }).cache;
    is-deeply @i[^5].List, (1, 10, 2, 20, 3), 'protect: in an infinite loop';
}
