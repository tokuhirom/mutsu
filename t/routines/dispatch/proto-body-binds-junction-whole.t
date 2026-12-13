use Test;

# A `proto` with a body binds its own signature before any autothreading:
# a `|capture` proto takes a Junction whole and runs its body (which can
# refuse it), and its `{*}` threads the Junction over the candidates by
# calling the routine again per eigenstate. Calls used to thread first, so
# the proto body never saw the Junction (LibTmux's `proto method
# command(|operation)` admission check). Checked against rakudo.

plan 8;

my @seen;
role R {
    proto method command(|operation) {
        die 'refused' if operation.list.first(Junction);
        {*}
    }
    multi method command(Int:D $x) { $x }
}
class C does R {}
throws-like { C.new.command(any(1, 2)) }, X::AdHoc, message => 'refused',
    'a role proto method body sees the Junction and can refuse it';
is C.new.command(3), 3, 'an ordinary argument still dispatches';

class D {
    proto method m(|c) { @seen.push: c.list.map(*.^name).join(','); {*} }
    multi method m(Int $x) { "m$x" }
}
@seen = ();
is D.new.m(any(1, 2)).raku, any('m1', 'm2').raku, 'a proto method threads at its {*}';
is-deeply @seen, ['Junction', 'Int', 'Int'], '...running its body once whole, then per eigenstate';

proto f(|c) { @seen.push: c.list.map(*.^name).join(','); {*} }
multi f(Int $x) { "f$x" }
@seen = ();
is f(any(1, 2)).raku, any('f1', 'f2').raku, 'a proto sub threads at its {*}';
is-deeply @seen, ['Junction', 'Int', 'Int'], '...running its body once whole, then per eigenstate';

proto g(|) {*}
multi g(Int $x) { "g$x" }
is g(all(1, 2)).raku, all('g1', 'g2').raku, 'an onlystar proto still threads';

proto h(|c) { {*} }
multi h(Int $x, :$k) { "h$x$k" }
is h(1, :k(any('a', 'b'))).raku, any('h1a', 'h1b').raku, 'a Junction named argument threads at {*}';
