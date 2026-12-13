use Test;

# A multi candidate dispatched from a proto with a block body runs inside the
# proto's frame: `callframe(1).code` from the candidate is that candidate (a
# `.multi`), and `callframe(2).code` is the proto, which dispatches again.
# The candidate's frame used to answer the dispatcher (#21662). And a
# variable bound to a `Proxy` is invoked through what its FETCH answers
# (it died "No such method 'CALL-ME' for invocant of type 'Sub'").
# Self::Recursion's `&_` relies on both. Checked against rakudo.

plan 7;

sub frames { (callframe(1).code, callframe(2).code) }

proto cu(|) {{*}}
multi cu(Int $x) { frames() }
my ($candidate, $proto) = cu(1);
is $candidate.name, 'cu', 'the candidate frame names the routine';
ok $candidate.multi, "the candidate frame's code is a multi candidate";
ok $proto.is_dispatcher, "the proto frame's code is the dispatcher";

proto count-up(|) {{*}}
multi count-up(Int) { 'done' }
multi count-up(Int $x where * <= 3) { my $d = callframe(1).code; ($x, |$d($x + 1)) }
is-deeply count-up(1), (1, 2, 3, 'done'), "a candidate's frame calls back into the dispatch";

sub plain($x) { "p$x" }
my $fn := Proxy.new: FETCH => method () { &plain }, STORE => method ($) { };
is $fn(1), 'p1', 'a Proxy-bound variable is called through its FETCH';

sub holder is rw {
    my &c;
    Proxy.new: FETCH => method () { &c }, STORE => method (&new is raw) { &c = &new }
}
my $held := holder;
$held = &plain;
is $held(2), 'p2', 'a Proxy that stored a routine calls it';
$held = &count-up;
is-deeply $held(3), (3, 'done'), 'a Proxy that stored a multi dispatches it';
