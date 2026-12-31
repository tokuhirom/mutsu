# `given`/`when` ladders in methods called often enough to be compiled.
# No `use Test`: it sets the latches that keep some bodies interpreted.
my $n = 0;
my $failed = 0;
sub check($got, $want, $what) {
    $n++;
    my $ok = $got eqv $want;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got {$got.raku}, expected {$want.raku}" unless $ok;
}

class Foo { has $.x = 1 }
class Bar is Foo { }
class Num2 { method Numeric { 2 }; method Str { "two" } }

class O {
    has $.n = 0;
    has $!kind = 2;
    method lit($x)    { given $x { when 1 { 'one' }; when 2 { 'two' }; when 'a' { 'A' }; default { 'other' } } }
    method str($x)    { given $x { when 'a' { 1 }; when 'bc' { 2 }; when '2' { 3 }; default { 0 } } }
    method type($x)   { given $x { when Int { 'int' }; when Str { 'str' }; when Bar { 'bar' }; when Foo { 'foo' }; default { 'other' } } }
    method mixed($x)  { given $x { when 0 { 'zero' }; when Int { 'int' }; when '' { 'empty' }; when Str { 'str' }; default { 'other' } } }
    method store($x)  { my $r = 'none'; given $x { when 1 { $r = 'one' }; when 2 { $r = 'two' }; default { $r = 'other' } }; $r }
    method add($x)    { my $r = 10; given $x { when 1 { $r = $r + 1 }; when 2 { $r = $r * 2 }; default { $r = $r - 1 } }; $r }
    method typed($x)  { my Int $r = 0; given $x { when 1 { $r = 5 }; default { $r = 7 } }; $r + 1 }
    method empty($x)  { my $r = 3; given $x { when 1 { }; when 2 { $r = 4 }; default { } }; $r }
    method ret($x)    { given $x { when 1 { return 'returned' }; when 2 { 'two' }; default { return 'default' } }; 'after' }
    method attr()     { given $!kind { when 1 { 'one' }; when 2 { 'two' }; default { 'other' } } }
    method set($k)    { $!kind = $k; given $!kind { when 1 { 'one' }; when 2 { 'two' }; default { 'other' } } }
    method expr($x)   { given $x + 1 { when 1 { 'one' }; when 2 { 'two' }; default { 'other' } } }
    method sum($x, $y) { given $x { when 1 { $y + 1 }; when 2 { $y * $y }; default { $y - 1 } } }
    method tern($x, $y) { given $x { when 1 { $y ?? 'yes' !! 'no' }; default { 'd' } } }
    method twice($x)  { my $a = do given $x { when 1 { 'a' }; default { 'b' } }; my $b = do given $a { when 'a' { 1 }; default { 2 } }; "$a$b" }
    method nested($x, $y) { given $x { when 1 { given $y { when 1 { '11' }; default { '1x' } } }; default { 'x' } } }
    method loop($k)   { my $s = 0; for ^$k -> $i { given $i { when 0 { $s = $s + 1 }; when 1 { $s = $s + 10 }; default { $s = $s + 100 } } }; $s }
    method list(@l)   { my $s = ''; for @l -> $i { given $i { when Int { $s = 'i' }; when 'a' { $s = 'a' }; default { $s = 'o' } } }; $s }
    method count($x)  { $!n++; given $x { when 1 { $!n + 1 }; default { $!n } } }
    method topic-after($x) { my $r; given 5 { given $x { when 1 { $r = 1 }; default { $r = 2 } }; $r = "$r$_" }; $r }
    method with($x)   { with $x { $_ + 1 } else { 'undefined' } }
    method with-two($x, $y) { with $x { $y - $_ } }
    method plain($x)  { given $x { $_ * $_ } }
    method after($x)  { $_ + 1 with $x }
    method itself($x) { with $x { $_ } }
    method less($x)   { given $x { when 1 { $_ < 2 }; default { $_ > 2 } } }
    method step($x is copy) { with $x { $x = $_ + 1 }; $x }
    method copy($x is copy) { given $x { when 1 { $x = 9 }; default { $x = 8 } }; $x }
}

my $o = O.new;
sub hot($what, @cases) {
    my %got;
    for ^450 -> $round {
        for @cases.kv -> $i, $case {
            my ($code, $want) = $case.list;
            my $got = $code();
            %got{$i} //= $round unless $got eqv $want;
        }
    }
    for @cases.kv -> $i, $case {
        my $first = %got{$i};
        check $first.defined ?? "wrong from round $first: { $case[0]().raku }" !! 'right', 'right', "$what, case $i";
    }
}

hot 'literals', [ [{ $o.lit(1) }, 'one'], [{ $o.lit(2) }, 'two'], [{ $o.lit('a') }, 'A'], [{ $o.lit(3) }, 'other'],
                  [{ $o.lit(2.0) }, 'two'], [{ $o.lit(1e0) }, 'one'], [{ $o.lit('1') }, 'one'], [{ $o.lit(True) }, 'one'], [{ $o.lit(<2>) }, 'two'] ];
hot 'strings', [ [{ $o.str('a') }, 1], [{ $o.str('bc') }, 2], [{ $o.str('b') }, 0], [{ $o.str(2) }, 3], [{ $o.str(7) }, 0], [{ $o.str(<2>) }, 3] ];
hot 'types', [ [{ $o.type(1) }, 'int'], [{ $o.type('a') }, 'str'], [{ $o.type(Foo.new) }, 'foo'], [{ $o.type(Bar.new) }, 'bar'],
               [{ $o.type(1.5) }, 'other'], [{ $o.type(Int) }, 'int'], [{ $o.type(Nil) }, 'other'], [{ $o.type([1]) }, 'other'], [{ $o.type(True) }, 'int'] ];
hot 'mixed', [ [{ $o.mixed(0) }, 'zero'], [{ $o.mixed(3) }, 'int'], [{ $o.mixed('') }, 'zero'], [{ $o.mixed('q') }, 'str'], [{ $o.mixed(1.5) }, 'other'] ];
hot 'stores', [ [{ $o.store(1) }, 'one'], [{ $o.store(2) }, 'two'], [{ $o.store(3) }, 'other'], [{ $o.store('2') }, 'two'] ];
hot 'sums in a store', [ [{ $o.add(1) }, 11], [{ $o.add(2) }, 20], [{ $o.add(3) }, 9], [{ $o.add(1.0) }, 11], [{ $o.add('2') }, 20] ];
hot 'typed store', [ [{ $o.typed(1) }, 6], [{ $o.typed(2) }, 8] ];
hot 'empty clauses', [ [{ $o.empty(1) }, 3], [{ $o.empty(2) }, 4], [{ $o.empty(3) }, 3] ];
hot 'return', [ [{ $o.ret(1) }, 'returned'], [{ $o.ret(2) }, 'after'], [{ $o.ret(3) }, 'default'] ];
hot 'an attribute', [ [{ O.new.attr }, 'two'], [{ $o.set(1) }, 'one'], [{ $o.attr }, 'one'], [{ $o.set(7) }, 'other'], [{ $o.set('2') }, 'two'] ];
hot 'an expression', [ [{ $o.expr(0) }, 'one'], [{ $o.expr(1) }, 'two'], [{ $o.expr(5) }, 'other'], [{ $o.expr(1.0) }, 'two'] ];
hot 'computed values', [ [{ $o.sum(1, 4) }, 5], [{ $o.sum(2, 4) }, 16], [{ $o.sum(3, 4) }, 3], [{ $o.sum(2, 1.5) }, 2.25], [{ $o.sum(2, Num2.new) }, 4], [{ $o.sum(1, 2**62) }, 2**62 + 1] ];
hot 'a condition', [ [{ $o.tern(1, 0) }, 'no'], [{ $o.tern(1, 'x') }, 'yes'], [{ $o.tern(2, 1) }, 'd'] ];
hot 'two ladders', [ [{ $o.twice(1) }, 'a1'], [{ $o.twice(2) }, 'b2'] ];
hot 'nested ladders', [ [{ $o.nested(1, 1) }, '11'], [{ $o.nested(1, 2) }, '1x'], [{ $o.nested(2, 1) }, 'x'] ];
hot 'in a loop', [ [{ $o.loop(1) }, 1], [{ $o.loop(4) }, 211] ];
hot 'over a list', [ [{ $o.list([1, 'a']) }, 'a'], [{ $o.list(['a', 1.5]) }, 'o'], [{ $o.list([2, 1]) }, 'i'] ];
hot 'the outer topic', [ [{ $o.topic-after(1) }, '15'], [{ $o.topic-after(2) }, '25'] ];
hot 'a copy parameter', [ [{ $o.copy(1) }, 9], [{ $o.copy(2) }, 8] ];

hot 'with', [ [{ $o.with(1) }, 2], [{ $o.with(Int) }, 'undefined'], [{ $o.with(1.5) }, 2.5], [{ $o.with('3') }, 4], [{ $o.with(Num2.new) }, 3] ];
hot 'with and a parameter', [ [{ $o.with-two(1, 5) }, 4], [{ $o.with-two(1.5, 5) }, 3.5] ];
hot 'a plain given', [ [{ $o.plain(3) }, 9], [{ $o.plain('3') }, 9] ];
hot 'a trailing with', [ [{ $o.after(3) }, 4], [{ $o.after(1.5) }, 2.5] ];
hot 'the topic itself', [ [{ $o.itself(3) }, 3], [{ $o.itself('a') }, 'a'] ];
hot 'the topic compared', [ [{ $o.less(1) }, True], [{ $o.less(2) }, False], [{ $o.less(3.5) }, True] ];
hot 'the topic in a store to its source', [ [{ $o.step(3) }, 4], [{ $o.step(1.5) }, 2.5] ];

{
    my $c = O.new;
    my $bad;
    for 1..600 -> $i {
        my $got = $i %% 2 ?? $c.count(1) !! $c.count('1.0');
        $bad //= "$i: $got" unless $got == $i + 1;
    }
    check $bad // 'right', 'right', 'an attribute stepped before the ladder is stepped once';
}

say "1..$n";
exit($failed ?? 1 !! 0);
