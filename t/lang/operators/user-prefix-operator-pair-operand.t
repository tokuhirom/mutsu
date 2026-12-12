use Test;

# An operator's operand is positional: a user prefix operator applied to a
# colonpair receives the Pair, not a named argument (Symbol's `s:foo`).

plan 5;

sub prefix:<s>($p) { $p.raku }
is (s:foo1), ':foo1', 'a glued colonpair operand';
is (s :bar), ':bar', 'a spaced colonpair operand';
is (s (a => 1)), ':a(1)', 'a parenthesized fat-arrow pair';

sub prefix:<¬>($p) { $p.raku }
is (¬:baz), ':baz', 'a symbolic prefix with a colonpair operand';
is (¬(:q)), ':q', 'a symbolic prefix with a parenthesized colonpair';
