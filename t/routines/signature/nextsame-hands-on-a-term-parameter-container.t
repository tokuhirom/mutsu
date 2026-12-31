use Test;

# `nextsame` and its kin give the next candidate the container that a `\h` of
# the running one is bound to, not a variable of that name (#15786).

plan 29;

sub same($what, $want, |c) { is c.list.map(*.raku).join(' '), $want, $what }

multi a(Int \h where 1) { h++; nextsame }; multi a(Int \h) { h++; nextsame }; multi a(\h) { h++; h }
{ my $v = 1; my $r = a($v); same 'chain3', '4 4', $r, $v }
{ my $v = 1; for 1 { my $r = a($v); same 'chain3 block', '4', $r }; same 'v', '4', $v }
{ my $v = 5; for my @z = 1, 1 -> $v is rw { a($v) }; same 'rw loop', '5 [4, 4]', $v, @z }
multi b(Int \h, :$n) { h = 3; callsame; h + 1 }; multi b(\h, :$n) { h *= 10; 'x' }
{ my $v = 1; my $r = b($v, :n); same 'callsame', '31 30', $r, $v }
{ my $v = 1; my $r = b(:n, $v); same 'named first', '31 30', $r, $v }
{ my @a = 1, 2; b(@a[1], :n); same 'element', '[1, 30]', @a }
{ my %h = a => 1; b(%h<a>); same 'hash element', '{:a(30)}', %h }
{ my $r = (try { b(4, :n) }); same 'literal', '"X::Assignment::RO"', $!.^name }
multi c(Int \h, $x) { nextsame }; multi c(\h, $x) { h = $x; h }
sub s1 { my $v = 1; my $x = 2; { my $x = 9; c($v, $x) }; ($v, $x) }; same 'second arg', '(9, 2)', s1;
multi d(Int \h) { my \h2 = h; { nextsame } }; multi d(\h) { h = 9 }
{ my $v = 1; d($v); same 'in a block', '9', $v }
multi e(Int \h) { my $f = { callsame }; $f(); h }; multi e(\h) { h = 9 }
{ my $v = 1; my $r = e($v); same 'in a closure', '9 9', $r, $v }
multi f(Int \h) { if h { nextsame } }; multi f(\h) { h = 9 }
{ my $v = 1; f($v); same 'in an if', '9', $v }
multi g(Int \h) { nextwith(h) }; multi g(\h) { h = 9 }
{ my $v = 1; g($v); same 'nextwith', '9', $v }
multi j(Int \h) { nextsame }; multi j($h is rw) { $h = 9; $h }
{ my $v = 1; my $r = j($v); same 'to an is rw', '9 9', $r, $v }
multi k(Int \h) { nextsame }; multi k($h is copy) { $h = 9; $h }
{ my $v = 1; my $r = k($v); same 'to an is copy', '9 1', $r, $v }
multi l(Int \h) { nextsame }; multi l($h) { $h.VAR.^name ~ $h }
{ my $v = 1; my $r = l($v); same 'to a $h', '"Scalar1" 1', $r, $v }
multi m(Int \h, *@r) { nextsame }; multi m(\h, *@r) { h = @r.sum }
{ my $v = 1; m($v, 2, 3); same 'slurpy', '5', $v }
multi n(@h) { nextsame }; multi n(\h) { h = 7, 8 }
{ my @v = 1, 2; n(@v); same 'array', '[7, 8]', @v }
multi o(Pair \h) { nextsame }; multi o(\h) { h = 9; h }
{ my $v = (a => 1); my $r = o($v); same 'pair', '9 9', $r, $v }
multi q(Int \h) { sub t { }; t; nextcallee()(h) }; multi q(\h) { h = 9 }
{ my $v = 1; q($v); same 'nextcallee', '9', $v }
multi rec(Int \h, $d) { $d ?? rec(h, $d - 1) !! nextsame }; multi rec(\h, $d) { h = 40 + $d }
{ my $v = 1; rec($v, 3); same 'recursive', '40', $v }

# Item 0 of a value that is no list is the variable that holds it, also
# through a `\h`.
{
    sub f(\h) { h[0] = 7 }
    sub g(\h, :$n) { h[0] = c => 5 }
    my $p = (b => 5); f($p); is-deeply $p, 7, 'a Pair';
    $p = (b => 5); g($p, :n); is-deeply $p, (c => 5), 'a Pair beside a named argument';
    my $q = (b => 5); my $s = { $q }; $q[0] = 8; is-deeply $q, 8, 'a Pair in a captured variable';
    is-deeply $s(), 8, 'which the closure sees';
    my $v = v1.2; f($v); is-deeply $v, 7, 'a Version';
    my $w = v1.2; $w[0] = 8; is-deeply $w, 8, 'and in the variable itself';
    my $r = (b => 5); throws-like { $r[1] = 2 }, X::OutOfRange, 'there is no item 1';
}
