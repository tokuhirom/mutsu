use Test;

# A multi family's `.wrap` chain lives on the family (ADR-20889 W1), not under
# its name: a same-named family another scope declares does not see it, and
# every `&name` mention of the one family shares it.

plan 7;

{
    multi f(Int $x) { "A $x" }
    &f.wrap(-> |c { "wrapped(" ~ callsame() ~ ")" });
    is f(1), 'wrapped(A 1)', 'a wrapped multi family runs its wrapper';
}
{
    multi f(Int $x) { "B $x" }
    is f(2), 'B 2', 'a same-named family of another scope is not wrapped';
}

multi g(Int $x) { "g $x" }
my $handle = &g.wrap(-> |c { "w(" ~ callsame() ~ ")" });
is g(3), 'w(g 3)', 'a top-level family call runs the wrapper';
is (&g)(4), 'w(g 4)', 'another &name mention of the family shares the chain';
$handle.restore;
is g(5), 'g 5', 'restoring the handle unwraps the family';

# rakudo's family proto is one object per declaration, not a closure clone
# per scope entry, so a wrap reaches the family of every entry.
sub make-family() { multi m(Int $x) { "m $x" }; &m }
my $first = make-family();
my $second = make-family();
$first.wrap(-> |c { "w1(" ~ callsame() ~ ")" });
is $first(6), 'w1(m 6)', 'the wrapped family runs its wrapper';
is $second(7), 'w1(m 7)', 'the family of another scope entry shares it';
