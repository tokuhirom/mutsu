use v6;
use Test;

plan 13;

# A `my` in an `if` branch whose name no other variable of the routine shares
# keeps only its slot: no env mirror is written at the declaration or removed
# at the branch's exit (#18274). These pin what that slot must still do.

sub shadow { my $x = 1; if True { my $x = 2 }; $x }
is shadow(), 1, 'a branch `my` that shadows an outer one leaves it alone';

sub fresh-scalar { my @r; for ^2 { if True { my $y; @r.push($y.raku); $y = 5 } }; @r.join(',') }
is fresh-scalar(), 'Any,Any', 'each entry of the branch gets a fresh scalar';

sub fresh-array { my @r; for ^2 { if True { my @a; @a.push(1); @r.push(@a.raku) } }; @r.join(',') }
is fresh-array(), '[1],[1]', 'each entry of the branch gets a fresh array';

sub fresh-hash { my @r; for ^2 { if True { my %h; %h{$_} = 1; @r.push(%h.elems) } }; @r.join(',') }
is fresh-hash(), '1,1', 'each entry of the branch gets a fresh hash';

sub closures { my @c; for ^3 { if True { my $v = $_; @c.push({ $v }) } }; @c».().join(',') }
is closures(), '0,1,2', 'a closure keeps the value of its own entry';

sub evaled { if True { my $z = 3; EVAL('$z') } }
is evaled(), 3, 'EVAL in the branch still sees the declaration';

sub typed {
    my @r;
    my $n = 0;
    while $n < 3 {
        if $n == 1 { my Int $q; @r.push($q.raku); $q = 7 }
        elsif $n == 2 { my Int $q = 9; @r.push($q) }
        $n++;
    }
    @r.join(',')
}
is typed(), 'Int,9', 'typed declarations in two branches';

sub two-branches { my $s = ''; for ^2 { if $_ { my $w = "a$_"; $s ~= $w } else { my $w = 'b'; $s ~= $w } }; $s }
is two-branches(), 'ba1', 'same name in two sibling branches';

sub destructure {
    my $k = 0;
    my $out;
    loop {
        if $k > 1 { my ($a, $b) = ($k, $k * 2); $out = "$a $b"; last }
        $k++;
    }
    $out
}
is destructure(), '2 4', 'a destructuring declaration in a branch';

sub in-gather { my @g = gather { for ^2 { if True { my $t = $_ * 3; take $t } } }; @g.join(',') }
is in-gather(), '0,3', 'a branch in a gather body';

sub nested-sub { my @r; for ^2 { if True { my $u = $_; my sub inner { $u * 10 }; @r.push(inner()) } }; @r.join(',') }
is nested-sub(), '0,10', 'a lexical sub in the branch reads the declaration';

sub incdec { if True { my $p = 1; $p++; $p++; $p } }
is incdec(), 3, 'increments of a branch declaration';

sub without-topic {
    my @r;
    for 'abcb'.comb.kv -> $i, $c {
        if $c eq 'b' { my $lt = 'abcb'.index('c', $i); without $lt { @r.push('none'); next }; @r.push($lt) }
    }
    @r.join(',')
}
is without-topic(), '2,none', 'a `without` on a branch declaration';
