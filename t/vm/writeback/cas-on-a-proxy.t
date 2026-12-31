use Test;

# A Proxy has no atomic operations: `cas` dies instead of trying for ever.

plan 9;

class C {
    has $.v = 3;
    method p is rw { Proxy.new(FETCH => { $!v }, STORE => -> $, \n { $!v = n }) }
}
my $o = C.new;
my $z := $o.p;
my $load = 'A Proxy container does not know how to do an atomic load';

for 'the answer of an accessor', { cas($o.p, { 5 }) },
    'a bound variable', { cas($z, { 5 }) },
    'a block that adds', { cas($z, { $_ + 1 }) },
    'a pointy block that adds', { cas($z, -> $v { $v + 1 }) },
    'a WhateverCode', { cas($z, * + 1) } -> $what, &code {
    try code();
    is $!.message, $load, $what;
}
dies-ok { cas($z, 3, 5) }, 'a new value';
is $o.v, 3, 'nothing is stored';

class D { has $.x is rw = 1 }
my $d = D.new;
cas($d.x, { (1, 2) });
is $d.x.raku, '$(1, 2)', 'cas stores a list as one item';
my $h = { a => 1 };
cas($h<a>, { [3, 4] });
is $h.raku, '${:a($[3, 4])}', 'in an element too';
