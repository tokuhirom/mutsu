use lib 't/lib';
use Test;
use CtorLaneFlatten;

# A constructor lane collapses the running frame's scoped env into one flat
# map that also holds its callers' names. A caller's same-named `:$xml` cell
# is then in that map, but it is not the frame's own `my $xml`: a read of the
# local must not adopt it. A debug build asserted on the read (ADR-0097 §15);
# DOM::Tiny's grammar action method hit it (#20424).

plan 2;

sub outer(Bool :$xml is copy) { $xml = True; CtorLaneFlatten::make(:$xml) }

is-deeply outer().List, (False, False, False),
    'the method reads its own local, not the caller\'s same-named cell';
is-deeply outer().List, (False, False, False), 'and again on a second call';
