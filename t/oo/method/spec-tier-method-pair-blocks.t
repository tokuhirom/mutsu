# `my %h = @a.map({ $_ => ... })` in a compiled body (ADR-22989): the block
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
for ^60 {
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

say "1..$n";
exit $failed ?? 1 !! 0;
