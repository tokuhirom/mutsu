use Test;
plan 10;

# A trait only sees earlier clauses of its declaration (#23411).
my @seen;
BEGIN @seen = ();
sub record(Mu:U $c, $label) {
    @seen.push: ($label,
        $c.^parents(:local).map(*.^name).join(','),
        $c.^parents.map(*.^name).join(','),
        $c.^roles_to_compose.map(*.^name).join(','),
        $c.^roles(:local).map(*.^name).join(',')).join('|');
}
multi trait_mod:<is>(Mu:U $c, :$trace!) { record($c, $trace) }
multi trait_mod:<is>(Mu:U $c, :$bare!) { record($c, 'bare') }
class B {}
class P is B {}
class Q {}
role R {}
role S {}
class C is trace('start') is P does R is bare is Q does S is trace('end') {
    BEGIN record(::?CLASS, 'body');
}
is @seen[0], 'start||||', 'no parent, implicit or explicit, at the first trait';
is @seen[1], 'bare|P|P,B|R|', 'a bare trait sees the preceding parent and queued role';
is @seen[2], 'end|P,Q|P,B,Q|R,S|', 'later arguments see both parents in C3 order';
is @seen[3], 'body|P,Q|P,B,Q|R,S|', 'a body BEGIN still sees the queue';
is C.^roles_to_compose.elems, 0, 'the queue is empty after composition';
is C.^roles(:local).map(*.^name).sort.join(','), 'R,S', 'the roles are now composed';
is C.^parents(:local).map(*.^name).join(','), 'P,Q', 'both parents remain';

class InBody {
    BEGIN record(::?CLASS, 'before');
    also is P;
    also does R;
    BEGIN record(::?CLASS, 'after');
}
is @seen[4], 'before||||', 'body clauses are not visible in the header';
is @seen[5], 'after|P|P,B|R|', 'body clauses become visible at their statements';
is InBody.^roles_to_compose.elems, 0, 'body role also leaves the queue';
