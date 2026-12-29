# `my %h = @a.map({ $_ => ... })`, and calls with a block after another
# (`.grep({ ... }).map({ ... })`), in a compiled body (ADR-22989): the block
# makes a Pair per element, and the hash takes them without a closure or a Seq.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

class M {
    has @.l;
    method seen()        { my %h = @!l.map({ $_ => 1 }); %h }
    method plus($k)      { my %h = @!l.map(-> $v { $v => $v + $k }); %h }
    method all($k)       { my %h = @!l.map({ $_ => $k }); %h }
    method star()        { my %h = @!l.map(* => 1); %h }
    method prefixed()    { my %h = @!l.map({ "k" ~ $_ => $_ * 2 }); %h }
    method indexed()     { my %h = @!l.kv.map(-> $i, $v { $v => $i }); %h }
    method count()       { my %h = @!l.map({ $_ => 1 }); %h.elems }
    method changed()     { my %h = @!l.map({ $_ => 1 }); %h<a> = 5; %h<a> + %h.elems }
    method pair($v)      { $v => 1 }
    method pairs()       { @!l.map({ $_ => 1 }).elems }
    method grown($k)     { my %h = @!l.map({ $_ => $k }); %h{$_}++ for @!l; %h }
}

my $m = M.new(l => <a b c>.Array);
my $i = M.new(l => [3, 1, 2]);
for ^300 {
    $m.seen; $i.seen; $i.plus(1); $m.all(2); $m.star; $i.prefixed; $m.indexed;
    $m.count; $m.changed; $m.pair('x'); $m.pairs; $m.grown(1);
}

sub text(%h) { %h.sort.map({ .key ~ '=' ~ .value.raku }).join(' ') }

check text($m.seen), 'a=1 b=1 c=1', 'text keys';
check text($i.seen), '1=1 2=1 3=1', 'Int keys';
check $i.seen.keys.sort.map(*.^name).join(' '), 'Str Str Str', 'which are text in the hash';
check text($i.plus(10)), '1=11 2=12 3=13', 'a value computed with a variable';
check text($m.all('z')), 'a="z" b="z" c="z"', 'a value of the method';
check text($m.all([1, 2])), 'a=$[1, 2] b=$[1, 2] c=$[1, 2]', 'an array as the value';
check text($m.star), 'a=1 b=1 c=1', '* => 1';
check text($i.prefixed), 'k1=2 k2=4 k3=6', 'computed keys';
check text($m.indexed), 'a=0 b=1 c=2', '.kv.map';
check $m.count, 3, 'the number of keys';
check $m.changed, 8, 'the hash can be written to';
check text($m.grown(4)), 'a=5 b=5 c=5', 'and its values too';
check $m.pair('q').key, 'q', 'its key';
check $m.pair(7).key, 7, 'an Int key of a Pair stays an Int';
check $m.pairs, 3, 'Pairs that are counted';

my $twice = M.new(l => <a b a>.Array);
check text($twice.seen), 'a=1 b=1', 'a key that comes twice';
check text($twice.indexed), 'a=2 b=1', 'keeps its last value';
check text(M.new(l => []).seen), '', 'no elements';
check text(M.new(l => [1.5, True]).seen), '1.5=1 True=1', 'other keys';
check text(M.new(l => [1, 'a']).seen), '1=1 a=1', 'mixed keys';

# One call with a block after another.
class C {
    has @.l;
    method kept-sum($k)   { @!l.grep({ $_ > $k }).map({ $_ * 10 }).sum }
    method kept($k)       { my @r = @!l.grep(* > $k).map(* + $k); @r.join(',') }
    method three()        { @!l.map({ $_ * 2 }).grep({ $_ %% 4 }).map(-> $v { $v + 1 }).join(',') }
    method sorted()       { @!l.map({ $_ * 3 }).sort({ -$_ }).join(',') }
    method after-sort()   { my @r = @!l.sort({ -$_ }).map({ $_ + 1 }); @r.join(',') }
    method first-big($k)  { @!l.map({ $_ * $k }).first({ $_ > 5 }) }
    method best()         { @!l.grep({ $_ > 1 }).max({ -$_ }) }
    method over-index()   { @!l.kv.map(-> $i, $v { $i * $v }).grep({ $_ > 1 }).elems }
    method into-hash()    { my %h = @!l.grep({ $_ > 1 }).map({ $_ => $_ + 1 }); %h }
    method same()         { my %h = @!l.map({ $_ => $_ }); %h }
    method same-copied()  { my %h = @!l.map({ "k$_" => $_ }); $_++ for %h.values; @!l.join(',') ~ ' ' ~ %h<k3> }
    method named($n)      { self."$n"() }
    method any-kept($k)   { so @!l.map({ $_ * 2 }).grep({ $_ > $k }) }
}
my $c = C.new(l => [3, 1, 4, 2]);
for ^300 {
    $c.kept-sum(1); $c.kept(1); $c.three; $c.sorted; $c.after-sort;
    $c.first-big(2); $c.best; $c.over-index; $c.into-hash; $c.any-kept(3);
    $c.same; $c.same-copied; $c.named('three'); $c.named('best');
}
check $c.kept-sum(1), 90, '.grep.map.sum';
check $c.kept-sum(9), 0, 'and nothing kept';
check $c.kept(2), '5,6', '.grep.map into an array';
check $c.three, '9,5', 'three calls';
check $c.sorted, '12,9,6,3', '.map.sort.join';
check $c.after-sort, '5,4,3,2', '.sort.map';
check $c.first-big(2), 6, '.map.first';
check $c.first-big(1), Nil, 'and nothing found';
check $c.best, 2, '.grep.max';
check $c.over-index, 2, '.kv.map.grep.elems';
check text($c.into-hash), '2=3 3=4 4=5', '.grep.map into a hash';
check text($c.same), '1=1 2=2 3=3 4=4', 'the element as key and value';
check $c.same-copied, '3,1,4,2 4', 'the hash holds a copy';
check $c.named('best'), 2, 'a method by its name in a string';
check $c.named('three'), '9,5', 'and another at the same call';
check $c.any-kept(7), True, 'so .map.grep';
check $c.any-kept(8), False, 'and nothing kept';
check C.new(l => []).kept-sum(1), 0, 'no elements';
check C.new(l => [1.5, 2e0]).kept-sum(1), 35e0, 'numbers of other kinds';

say "1..$n";
exit $failed ?? 1 !! 0;
