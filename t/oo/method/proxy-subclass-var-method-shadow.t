use Test;

plan 7;

# The `.VAR` object of a `Proxy` subclass is an instance of that class: its
# own methods come before the built-in rows, as an instance's do (#14855).
# These check the answers stay right on warm call sites.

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
