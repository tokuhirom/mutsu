use Test;

plan 12;

# The `.VAR` object of a `Proxy` subclass is an instance of that class: its
# own methods come before the built-in rows, as an instance's do (#14855).
# A call site that answered such a call answers the next one from its inline
# cache, keyed by the subclass. These check the answers stay right on warm
# call sites.

my class P is Proxy {
    has $!set is default(False);
    has $!count = 0;
    method is-set { ⚛$!set }
    method mark { $!set = True; ++$!count }
    method count { $!count }
    method elems { 'P.elems' }
    method Str { 'P.Str' }
}
my $p := P.new(FETCH => -> $ { 42 }, STORE => -> $, $ { });

my @r;
@r.push: $p.VAR.is-set for ^3;
is @r.join(','), 'False,False,False', '.VAR method of a Proxy subclass, warm';
$p.VAR.mark for ^4;
is $p.VAR.is-set, True, 'an attribute write through a .VAR method sticks';
is $p.VAR.count, 4, 'every call ran the user method';
my @e;
@e.push: $p.VAR.elems for ^3;
is @e[2], 'P.elems', 'a user method shadows the built-in row on the .VAR object';
is $p.VAR.Str, 'P.Str', 'a user Str on the .VAR object';
is $p.VAR.^name, 'P', '.VAR is the Proxy subclass object';
is $p, 42, 'the Proxy still FETCHes';

# --- the site cache ------------------------------------------------------------
{
    my class R is Proxy {
        has $!v = 0;
        method add($n) { $!v += $n }
        method v { $!v }
        method greet { 'R' }
    }
    my class S { method greet { 'S' } }
    my $r := R.new(FETCH => -> $ { 42 }, STORE => -> $, $ { });
    my $s = S.new;
    $r.VAR.add($_) for 1..5;
    is $r.VAR.v, 15, 'a .VAR method with an argument, warm';
    my @g;
    for ^4 -> $i { @g.push: ($i %% 2 ?? $r.VAR !! $s).greet }
    is @g.join(','), 'R,S,R,S', 'one site, a Proxy .VAR object and an instance alternately';
    my @o;
    @o.push: ($r.VAR.?nope // 'none') for ^3;
    is @o.join(','), 'none,none,none', '.? on a missing method of the .VAR object';
    my $r2 := R.new(FETCH => -> $ { 1 }, STORE => -> $, $ { });
    $r2.VAR.add(100);
    is ($r.VAR.v, $r2.VAR.v).join(','), '15,100', 'each Proxy keeps its own attributes';
    my @j;
    @j.push: $r.VAR.add(1|2).^name for ^2;
    is @j[1], 'Junction', 'a Junction argument autothreads';
}
