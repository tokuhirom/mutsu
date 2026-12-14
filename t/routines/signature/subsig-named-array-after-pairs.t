use Test;

# #22180: after a Hash's pairs were iterated, a named `@`/`%` part of a
# destructuring sub-signature binds the value, not the value's container.

plan 5;

my %h = props => ["a", "b"];
for %h.pairs { .value }

sub d(%x (:@props!)) { my @seen; for @props -> $p { @seen.push: $p }; @seen }
is-deeply d(%h), ["a", "b"], 'a named @ part iterates its elements';

sub c(:%spec! (:@props!)) { @props.map(*.uc).List }
is-deeply c(:spec(%h)), ("A", "B"), 'nested under a named hash parameter';

sub f(%x (:@props)) { @props.push: "c" }
f(%h);
is-deeply %h<props>, ["a", "b", "c"], 'the part still aliases the Hash value';

my %g = m => {a => 1};
%g.first({ .value });
sub g(%x (:%m)) { %m.keys.List }
is-deeply g(%g), ("a",), 'a named % part binds the Hash value';

sub h(%x (:props(@p))) { @p.elems }
is h(%h), 3, 'the renamed form agrees';
