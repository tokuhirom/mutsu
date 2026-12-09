use Test;

# Rakudo sorts every candidate of a multi into tiers by narrowness, once and
# for every call -- the candidates a given call cannot bind included. An
# argument that two incomparable candidates both accept is ambiguous only when
# they share a tier. Here the unbindable `multi t(Term::My)` is narrower than
# `multi t(Term)`, which pushes `Term` into the second tier, so
# `multi t(Ident)` (first tier) wins for a `Term::Ident`. This is Alma's
# linter `traverse` (REA sweep #20342).

plan 5;

role Term { }
class Ident { }
class Term::Ident is Ident does Term { }
class Term::My does Term { }

multi t(Ident $i)    { 'ident' }
multi t(Term $t)     { 'term' }
multi t(Term::My $m) { 'my' }

is t(Term::Ident.new), 'ident', 'an unbindable narrower candidate splits the tie by tier';
is t(Term::My.new), 'my', 'the narrowest candidate still wins its own call';
is t(Ident.new), 'ident', 'a plain Ident';

# Without the narrower candidate both share the first tier: ambiguous.
multi u(Ident $i) { 'ident' }
multi u(Term $t)  { 'term' }
throws-like { u(Term::Ident.new) }, X::Multi::Ambiguous,
    'two incomparable candidates in one tier stay ambiguous';

# The same holds for lexical multis declared in a block, as in Alma.
{
    my multi v(Ident $i)    { 'ident' }
    my multi v(Term $t)     { 'term' }
    my multi v(Term::My $m) { 'my' }
    is v(Term::Ident.new), 'ident', 'and for lexical multis';
}
