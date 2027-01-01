# Ops that a method runs in its compiled body once it is hot: `:delete` on a
# hash, a comparison with a Junction, and `(elem)`. Every answer must stay the
# same before and after that point.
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
    has %!h;
    has %.typed-default is default(7);
    has Int %!int;
    has @!a = 1, 2.5, 'x', 3e0;
    has @!objects;
    has $!seen = 0;
    method put-del($k) { %!h{$k} = 1; my $r = %!h{$k}:delete; $r, %!h.elems }
    method del-value($k) { %!h{$k} = $k ~ '!'; %!h{$k}:delete }
    method del($k) { %!h{$k}:delete }
    method del-list(@k) { %!h{@k}:delete }
    method keep($k, $v) { %!h{$k} = $v; %!h.elems }
    method bind($k, $v is rw) { %!h{$k} := $v }
    method counted($k) { $!seen = $!seen + 1; %!h{$k}:delete; $!seen }
    method own($k) { my %o; %o<a> = 1; %o{$k} = 2; %o{$k}:delete; %o.elems }
    method own-value($k) { my %o; %o{$k} = 2; %o{$k}:delete }
    method int-del($k) { %!int{$k} = 3; %!int{$k}:delete }
    method int-absent($k) { %!int{$k}:delete }
    method default-del($k) { %!typed-default{$k}:delete }
    method in($v) { $v (elem) @!a }
    method in-u($v) { $v ∈ @!a }
    method in-list($v, $l) { $v (elem) $l }
    method into($o) { @!objects = $o, 2; $o (elem) @!objects }
    method any($v) { $v == any(1, 2, 3) }
    method any-true($v) { if $v == any(1, 2, 3) { 'in' } else { 'out' } }
    method all-true($v) { $v > all(1, 2, 3) ?? 'above' !! 'not' }
    method one-true($v) { $v == one(1, 2, 2) ?? 'one' !! 'not' }
    method none-true($v) { $v == none(1, 2) ?? 'none' !! 'some' }
    method ne($v) { $v != any(1, 2) }
    method ne-all($v) { $v != all(1, 2) }
    method ne-none($v) { $v != none(1, 2) }
    method ne-one($v) { $v != one(1, 2) }
    method ne-left($v) { any(1, 2) != $v }
    method ne-if($v) { if $v != any(1, 2) { 'other' } else { 'same' } }
    method ne-count { my $r = 0; my $q = 0; while $r < 3000 { $r++; $q++ if $r != any(5, 2000) }; $q }
    method ne-while { my $r = 0; while $r != all(3, 4) { $r++; last if $r > 5 }; $r }
    method left($v) { any(1, 2) < $v ?? 'less' !! 'not' }
    method not($v) { !($v == any(1, 2)) }
    method so($v) { so $v == any(1, 2) }
    method words($s) { $s.words.elems }
    method comb($s) { $s.comb.elems }
    method comb-re($s) { $s.comb(/\d+/).elems }
    method lines($s) { $s.lines.elems }
    method sorted { @!a[0, 1].sort.tail }
    method kept($s) { my $w = $s.words; my $n = $w.elems; $n, $w.elems }
    method both(Mu $j, Mu $k) { so $j == $k }
}
my $p = P.new;

check (repeated { $p.put-del('a').List }), (1, 0), 'a stored key is removed';
check (repeated { $p.put-del(5).List }), (1, 0), 'an Int key';
check (repeated { $p.del-value('k') }), 'k!', 'the removed value is the answer';
check (repeated { $p.del('absent') }), Any, 'an absent key answers Any';
check $p.keep('list', [1, 2]), 1, 'one entry';
check $p.del('list'), [1, 2], 'an Array entry';
{
    my $v = 4;
    $p.bind('b', $v);
    check $p.del('b'), 4, 'a bound entry answers its value';
    $v = 5;
    check $p.del('b'), Any, 'and is gone';
}
$p.keep($_, $_) for <x y z>;
check $p.del-list(<x y>), ('x', 'y'), 'a list of keys';
check $p.keep('z', 1), 1, 'one entry is left';
check (repeated { my $q = P.new; $q.counted('a'); $q.counted('a') }), 2, 'a store before the removal is kept';
check (repeated { $p.own('b') }), 1, 'a hash of the body';
check (repeated { $p.own-value('b') }), 2, 'its removed value';
check (repeated { $p.int-del('b') }), 3, 'a typed hash';
check (repeated { $p.int-absent('b') }), Int, 'an absent key of a typed hash';
check (repeated { $p.default-del('b') }), 7, 'an absent key of a hash with a default';

check (repeated { $p.in(1) }), True, '(elem) finds an Int';
check (repeated { $p.in-u('x') }), True, '∈ finds a Str';
check (repeated { $p.in(2) }), False, 'a value that is not there';
check $p.in('1'), False, 'a Str is no Int';
check $p.in(3), False, 'an Int is no Num';
check $p.in(3e0), True, 'a Num';
check $p.in(2.5), True, 'a Rat';
check $p.in(<1>), False, 'an allomorph is no Int';
check $p.in-list(2, 1..3), True, 'a Range';
check $p.in-list('a', { :a, :!b }), True, 'a Hash';
check $p.in-list('b', { :a, :!b }), False, 'a Hash with a false value';
check $p.in-list(2, set(1, 2)), True, 'a Set';
check $p.in-list(2, 2), True, 'a single value';
check $p.in-list(2, (1, 2)), True, 'a List';
check $p.in-list(NaN, (NaN,)), True, 'NaN';
check $p.into(P.new), True, 'an object';

check (repeated { $p.any(2).raku }), 'any(Bool::False, Bool::True, Bool::False)', 'a comparison answers a Junction';
check (repeated { $p.any-true(2) }), 'in', 'any, true';
check (repeated { $p.any-true(9) }), 'out', 'any, false';
check (repeated { $p.any-true(2.0) }), 'in', 'a Rat';
check (repeated { $p.ne(2).raku }), 'Bool::False', '!= any denies ==, in one Bool';
check $p.ne(5).raku, 'Bool::True', '!= any of others';
check (repeated { $p.ne-all(2).raku }), 'Bool::True', '!= all';
check (repeated { $p.ne-none(2).raku }), 'Bool::True', '!= none';
check $p.ne-none(5).raku, 'Bool::False', '!= none of others';
check (repeated { $p.ne-one(2).raku }), 'Bool::False', '!= one';
check (repeated { $p.ne-left(2).raku }), 'Bool::False', 'a Junction on the left of !=';
check (repeated { $p.ne-if(2) }), 'same', 'if with != any';
check $p.ne-if(2.0), 'same', '!= with a Rat';
check $p.ne-if(3e0), 'other', '!= with a Num';
check $p.ne-count, 2998, '!= any in a loop that gets hot';
check $p.ne-count, 2998, 'and once it is hot';
check (repeated { $p.ne-while }), 6, '!= all as a loop condition';
check $p.any-true('2'), 'in', 'a Str';
check (repeated { $p.all-true(4) }), 'above', 'all, true';
check (repeated { $p.all-true(3) }), 'not', 'all, false';
check (repeated { $p.one-true(1) }), 'one', 'one, true';
check (repeated { $p.one-true(2) }), 'not', 'one, false';
check (repeated { $p.none-true(3) }), 'none', 'none, true';
check (repeated { $p.none-true(1) }), 'some', 'none, false';
check (repeated { $p.left(2) }), 'less', 'a Junction on the left';
check (repeated { $p.not(1) }), False, '! of the answer';
check (repeated { $p.so(1) }), True, 'so of the answer';
check $p.both(any(1, 2), all(2, 2)), True, 'two Junctions';
check $p.both(any(1, any(5, 2)), 2), True, 'a nested Junction';

check (repeated { $p.words(' a bc  d ') }), 3, '.words.elems';
check $p.words(''), 0, 'of an empty string';
check $p.words(120), 1, 'of an Int';
check $p.words(<a b c>), 3, 'of a List';
check (repeated { $p.comb('abc') }), 3, '.comb.elems';
check $p.comb("e\x[301]a"), 2, 'counts characters';
check (repeated { $p.comb-re('a1b22') }), 2, '.comb with a pattern';
check (repeated { $p.lines("a\nb\n") }), 2, '.lines.elems';
check (repeated { $p.sorted }), 2.5, 'the end of a sorted list';
check (repeated { $p.kept('a b').List }), (2, 2), 'a Seq in a variable is counted twice';

say "1..$n";
exit $failed ?? 1 !! 0;
