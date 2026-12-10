use Test;

# A `multi` candidate declared later in its scope is a candidate from the
# scope's entry, beside a `proto`: rakudo makes the whole family at compile
# time. The scope's `proto` registers at its entry, ahead of the hoisted
# candidates, so its registration no longer clears them (#20907). Every
# expectation is what rakudo prints.

plan 9;

proto q(|) {*}
multi q(Int $x) { 'i' }
is &q.candidates.elems, 2, 'a later candidate is counted before its declaration';
is q(1e0), 'n', 'a call reaches a candidate declared after it';
multi q(Num $) { 'n' }
is q(1), 'i', 'the earlier candidate still answers';

sub f {
    proto p(|) {*}
    my $n = &p.candidates.elems;
    multi p(Int) { 'pi' }
    multi p(Str) { 'ps' }
    $n ~ p(1) ~ p('a')
}
is f(), '2pips', 'in a routine body';
is f(), '2pips', 'on every call';

{
    proto b(|) {*}
    is b('x'), 'bs', 'in a bare block, before every candidate';
    multi b(Str) { 'bs' }
}

if True {
    proto c(|) {*}
    is &c.candidates.elems, 1, 'in an if block';
    multi c(Str) { 'cs' }
}

# A proto with a body of its own still wraps the candidates.
proto w($x) { 'w:' ~ {*} }
is w(5), 'w:5', 'a proto body runs around a candidate declared after the call';
multi w(Int $x) { $x }

# Without a proto the family is hoisted too.
is &m.candidates.elems, 2, 'an implicit proto counts both candidates';
multi m(Int) { 1 }
multi m(Str) { 2 }
