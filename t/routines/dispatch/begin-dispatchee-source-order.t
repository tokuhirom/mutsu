use Test;

# A dispatchee a parse-time BEGIN adds to a `proto` takes its source position
# among the scope's candidates: right after the candidate the BEGIN follows,
# ahead of the ones declared after it, as on rakudo (#20934).

plan 6;

sub sigs(&r) { &r.candidates.map(*.signature.raku).join(' ') }

proto q(|) {*}
multi q(Int $x) { 'i' }
BEGIN &q.add_dispatchee(sub (Str $) { 's' });
multi q(Num $) { 'n' }
is sigs(&q), ':(Int $x) :(Str $) :(Num $)', 'unit level: the dispatchee sits between the candidates around it';
is q('x') ~ q(1) ~ q(1e0), 'sin', 'every candidate still dispatches';

sub nested {
    proto sub nq(|) {*}
    multi sub nq(Int $) { 'i' }
    BEGIN &nq.add_dispatchee(sub (Str $) { 's' });
    multi sub nq(Num $) { 'n' }
    BEGIN &nq.add_dispatchee(sub (Rat $) { 'r' });
    multi sub nq(Bool $) { 'b' }
    sigs(&nq)
}
is nested(), ':(Int $) :(Str $) :(Num $) :(Rat $) :(Bool $)',
    'a scope: each BEGIN\'s dispatchee follows the candidate before it';
is nested(), ':(Int $) :(Str $) :(Num $) :(Rat $) :(Bool $)',
    'a second entry of the scope keeps the order';

sub ahead {
    proto sub aq(|) {*}
    BEGIN &aq.add_dispatchee(sub (Str $) { 's' });
    multi sub aq(Int $) { 'i' }
    sigs(&aq)
}
is ahead(), ':(Str $) :(Int $)', 'a dispatchee added ahead of every candidate comes first';

proto dq(|) {*}
multi dq(Int $) { 'outer' }
sub derived {
    multi sub dq(Str $) { 's' }
    BEGIN &dq.add_dispatchee(sub (Rat $) { 'r' });
    multi sub dq(Num $) { 'n' }
    sigs(&dq)
}
is derived(), ':(Int $) :(Str $) :(Rat $) :(Num $)',
    'a derived dispatcher: the dispatchee follows the scope candidate before it';
