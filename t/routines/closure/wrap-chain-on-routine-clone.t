use Test;

# ADR-20889 W1 (#20889): a routine's wrap chain lives on the routine object.
# A closure clone made per scope entry is a different object, so a wrap stays
# on the clone it was made on, and two same-named routines of different scopes
# never share a chain. Every expectation is what rakudo prints.

plan 7;

sub plain-wp { sub wp { 'x' }; wp() }
sub wrapped-wp { sub wp { 'y' }; &wp.wrap(-> |c { 'W' ~ callsame() }); wp() }
is plain-wp() ~ wrapped-wp() ~ plain-wp(), 'xWyx',
    'a same-named routine of another scope does not run the wrapper';

sub outer($n) {
    sub inner { "i$n" }
    &inner.wrap(-> |c { '<' ~ callsame() ~ '>' }) if $n == 1;
    inner()
}
is outer(1) ~ outer(2), '<i1>i2', 'a run-time wrap stays on the clone it was made on';

sub kept-handle {
    sub kh { 'k' }
    my $h = &kh.wrap(-> |c { 'K' ~ callsame() });
    (&kh, $h)
}
my ($kh, $handle) = kept-handle();
is $kh(), 'Kk', 'a clone kept past its scope keeps its wrapper';
ok $handle.restore, '.restore through a handle kept past the scope';
is $kh(), 'k', 'and the clone runs unwrapped afterwards';

sub top { 't' }
&top.wrap(-> |c { 'T' ~ callsame() });
is await(start { top() }), 'Tt', 'a wrapped routine called from another thread runs its wrapper';

my &cl = &top.clone;
is cl(), 'Tt', 'a clone keeps the wrappers its routine had';
