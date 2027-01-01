# Slices of an attribute array in a method that runs hot, and so in its
# compiled body: a List of the elements' containers.
my $n = 0;
my $failed = 0;
sub check($got, $want, $name) {
    my $ok = $got eqv $want;
    ++$failed unless $ok;
    say ($ok ?? 'ok ' !! 'not ok ') ~ ++$n ~ " - $name" ~ ($ok ?? '' !! " (got {$got.raku}, wanted {$want.raku})");
}
sub repeated(&run) {
    my $first = run();
    for ^2500 { my $now = run(); return $now unless $now eqv $first }
    $first
}

class P {
    has @!a = 1, 2, 3, 4;
    has @.nested = [1, 2], [3], 5;
    has int @!native;
    submethod TWEAK { @!native = 7, 8, 9 }
    has Int @!typed = 4, 5, 6;
    method two { @!a[0..1] }
    method excl { @!a[1..^3] }
    method upto($n) { @!a[^$n] }
    method from($i, $j) { @!a[$i..$j] }
    method rest($n) { @!a[$n..*] }
    method behind { @!a[1^..*] }
    method tail { @!a[1..*].join('-') }
    method bump-rest { $_ = $_ + 1 for @!a[2..*]; @!a.join(',') }
    method rest-nat { @!native[1..*].List }
    method picks { @!a[0, 2] }
    method twice { @!a[1, 1].join('-') }
    method picks-past { @!a[3, 9].raku }
    method picks-nested { @!a[(0, 1), 2].raku }
    method picks-str { @!a['0', '2'].List }
    method picks-item { my $i = (0, 2); @!a[$i] }
    method bump-picks { $_ = $_ + 1 for @!a[0, 3]; @!a.join(',') }
    method has($v) { $v (elem) @!a }
    method sum { @!a[1..2].sum }
    method joined { @!a[0..2].join('-') }
    method elems { @!a[0..2].elems }
    method copy { my @c = @!a[0..1]; @c[0] = 99; @!a[0] }
    method after-store($v) { @!a[0] = $v; @!a[0..1].List }
    method nest { @!nested[0..1] }
    method nat { @!native[0..1].List }
    method typed { @!typed[0..1].List }
    method all { @!a }
    method bump { $_ = $_ + 1 for @!a[0..1]; @!a.join(',') }
    method list-index(@i) { @!a[@i] }
    method one($i) { @!a[$i] }
    method of(@x) { @x[0..1] }
}

my $p = P.new;
check (repeated { $p.two }), (1, 2), 'the first two';
check $p.two.^name, 'List', 'a List';
check (repeated { $p.excl }), (2, 3), '..^';
check (repeated { $p.upto(3) }), (1, 2, 3), '^$n';
check $p.upto(0), (), 'of nothing';
check $p.from(2, 1), (), 'an empty range';
check $p.from(3, 5), (4, Any, Any), 'a range past the end';
check $p.from(8, 9), (Any, Any), 'a range outside';
check (repeated { $p.rest(1) }), (2, 3, 4), 'from one to the end';
check $p.rest(4), (), 'from the end';
check $p.rest(9), (), 'from past the end';
check (repeated { $p.behind }), (3, 4), '1^..*';
check (repeated { $p.tail }), '2-3-4', '.join of the rest';
check (repeated { $p.rest-nat }), (8, 9), 'the rest of a native array';
check (repeated { P.new.bump-rest }), '1,2,4,5', 'writes through the rest';
check (repeated { $p.picks }), (1, 3), 'a list of indices written out';
check (repeated { $p.twice }), '2-2', 'the same one twice';
check (repeated { $p.picks-past }), '(4, Any)', 'one past the end';
check (repeated { $p.picks-nested }), '((1, 2), 3)', 'a nested list';
check (repeated { $p.picks-str }), (1, 3), 'strings as indices';
check (repeated { $p.picks-item }), 3, 'a list in a $ is one index';
check (repeated { P.new.bump-picks }), '2,2,3,5', 'writes through picked elements';
check (repeated { $p.has(2) }), True, '(elem) of an array whose elements were handed out';
check (repeated { $p.has(9) }), False, '(elem), absent';
check (repeated { $p.sum }), 5, '.sum';
check (repeated { $p.joined }), '1-2-3', '.join';
check (repeated { $p.elems }), 3, '.elems';
check (repeated { $p.copy }), 1, 'an array assigned the slice has its own elements';
check (repeated { P.new.after-store(6) }), (6, 2), 'a store before the slice is seen';
check (repeated { $p.nest.raku }), '($[1, 2], $[3])', 'arrays stay itemized';
check (repeated { $p.nat }), (7, 8), 'a native array';
check (repeated { $p.typed }), (4, 5), 'a typed array';
check (repeated { $p.list-index([0, 2]) }), (1, 3), 'a list of indices';
check (repeated { $p.one(2) }), 3, 'one index';
check (repeated { $p.of([5, 6, 7]) }), (5, 6), 'an argument';
check (repeated { $p.of((5, 6, 7)) }), (5, 6), 'a List argument';
check P.new.bump, '2,3,3,4', 'the containers can be written';
{
    my $q = P.new;
    $q.two for ^500;
    my $s = $q.two;
    $s[0] = 50;
    check $q.all[0], 50, 'also by the caller';
    check $q.one(0), 50, 'and the method sees it';
}
{
    my $q = P.new;
    $q.bump for ^500;
    check $q.bump, '502,503,3,4', 'hot writes through a slice';
}

say "1..$n";
exit $failed ?? 1 !! 0;
