use Test;

# A multi-parameter `for` loop whose plain `$` parameters the body reaches
# only through their slots binds each batch straight into them. The binding
# must behave as the general bind does.

plan 18;

sub pairs-of($l) {
    my @out;
    for $l.list -> $a, $b { @out.push: "$a=$b" }
    @out.join(',')
}
is pairs-of(<a 1 b 2 c 3>), 'a=1,b=2,c=3', 'each batch binds its elements in order';

sub kv-of($l) {
    my @out;
    for $l.list.kv -> $i, $t { @out.push: $i ~ $t }
    @out.join
}
is kv-of(<x y z>), '0x1y2z', '.kv batches bind index and value';

sub short($l) {
    my @seen;
    for $l.list -> $a, $b { @seen.push: $a }
    @seen
}
throws-like { short(<a b c>) }, Exception,
    message => 'Too few positionals passed; expected 2 arguments but got 1',
    'a short last batch raises Too few positionals';
my @before;
try { for <p q r> -> $a, $b { @before.push: $a } }
is @before.join, 'p', 'the full batches ran before the short one died';

sub readonly-write($l) {
    for $l.list -> $a, $b { $a = 5 }
}
dies-ok { readonly-write(<a b>) }, 'a parameter stays readonly';
sub readonly-value-write($l) {
    my @z = do for $l.list -> $a, $b { $a = 9 };
    @z
}
dies-ok { readonly-value-write(<a b>) }, 'a parameter stays readonly in value position';

sub captured-outer {
    my $w = 'outer';
    my $cl = sub { for <a x b y> -> $k, $w { }; $w };
    $cl()
}
is captured-outer(), 'outer', 'a closed-over same-named variable reads its own value after the loop';

sub control($l) {
    my @out;
    my $redone = False;
    for $l.list -> $a, $b {
        next if $a eq 'skip';
        last if $a eq 'stop';
        if $a eq 'again' && !$redone { $redone = True; redo }
        @out.push: "$a$b";
    }
    @out.join(',')
}
is control(<x 1 skip 2 again 3 y 4 stop 5 z 6>), 'x1,again3,y4', 'next, last and redo';

sub nested($l) {
    my @out;
    for $l.list -> $a, $b {
        for <m n> -> $c, $d { @out.push: "$a$b$c$d" }
    }
    @out.join(',')
}
is nested(<a b c d>), 'abmn,cdmn', 'nested multi-parameter loops';

sub elems-of-array {
    my @a = 1, 2, 3, 4;
    my @out;
    for @a.kv -> $i, $v { @a[$i] = 0; @out.push: $v }
    (@out.join(','), @a.join(','))
}
is-deeply elems-of-array(), ('1,2,3,4', '0,0,0,0'), 'a parameter holds the element value';

sub proxy-elems {
    my $fetched = 0;
    my $p = Proxy.new(FETCH => { $fetched++; 42 }, STORE => -> $, $ { });
    my @l = (1, $p);
    my @out;
    for @l -> $a, $b { @out.push: $b; @out.push: $b }
    (@out.join(','), $fetched > 0)
}
is-deeply proxy-elems(), ('42,42', True), 'a Proxy element binds its fetched value';

sub eval-reads($l) {
    my @out;
    for $l.list -> $a, $b { @out.push: EVAL('$a ~ $b') }
    @out.join(',')
}
is eval-reads(<a 1 b 2>), 'a1,b2', 'EVAL in the body reads the parameters';

sub after-loop($l) {
    my $a = 'outer';
    for $l.list -> $a, $b { }
    $a
}
is after-loop(<x y>), 'outer', 'an outer same-named variable is untouched';

sub hash-kv {
    my %h = a => 1, b => 2;
    my @out;
    for %h.sort(*.key).map({ |(.key, .value) }) -> $k, $v { @out.push: "$k$v" }
    @out.join
}
is hash-kv(), 'a1b2', 'a flattened Seq source';

sub itemized {
    my @l = ([1, 2], [3, 4]);
    my @out;
    for @l -> $a, $b { @out.push: $a.raku; @out.push: $b.elems }
    @out.join(';')
}
is itemized(), '$[1, 2];2', 'an Array element binds itemized';

sub three($l) {
    my $s = '';
    for $l.list -> $x, $y, $z { $s ~= "[$x$y$z]" }
    $s
}
is three(1..6), '[123][456]', 'three parameters';

sub collected($l) {
    (for $l.list -> $a, $b { $a ~ $b }).join(',')
}
is collected(<a b c d>), 'ab,cd', 'a collecting loop';

sub method-call($l) {
    my @out;
    for $l.list -> $a, $b { @out.push: $a.uc ~ $b.chars }
    @out.join(',')
}
is method-call(<ab cde fg h>), 'AB3,FG1', 'method calls on the parameters';
