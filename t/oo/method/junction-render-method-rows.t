use Test;

# ADR-11276 §9.250: a Junction's `gist` and `raku` are `Junction`'s rows, which
# render each eigenstate by its own `gist`/`raku`, on every call route; the VM
# keeps no by-name gate that sends them past the native entry.

plan 9;

class E { method gist { 'e-g' }; method raku { 'E.r' } }

my $j = any(1, E.new, 'a');
is $j.gist, 'any(1, e-g, a)', 'gist of a temporary receiver';
is $j.raku, 'any(1, E.r, "a")', 'raku of a temporary receiver';

my $s = $j;
is $s.gist, 'any(1, e-g, a)', 'gist of a named receiver';
is $s.raku, 'any(1, E.r, "a")', 'raku of a named receiver';

my $m = 'gist';
is $j."$m"(), 'any(1, e-g, a)', 'gist through a dynamic name';

is all(1, 2).gist, 'all(1, 2)', 'plain eigenstates';
is one(Nil).raku, 'one(Nil)', 'a Nil eigenstate';
is $(any(1, 2)).raku, 'any(1, 2)', 'an itemized junction';
is (^3).map({ any($_, E.new).gist }).join('|'),
    'any(0, e-g)|any(1, e-g)|any(2, e-g)', 'a hot call site';
