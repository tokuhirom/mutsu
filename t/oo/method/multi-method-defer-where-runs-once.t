use Test;

# A multi method's deferral chain runs a candidate's `where` when the chain
# reaches it, once, and never for a candidate it does not reach (#20076).

plan 10;

my @log;
class C {
    multi method m(Int $x where { @log.push('m1'); True }) { @log.push('mb1'); 'm1' }
    multi method m(Int $x where { @log.push('m2'); True }) { @log.push('mb2'); 'm2' }

    multi method n(Int $x where { @log.push('n1'); True })  { @log.push('nb1'); nextsame }
    multi method n(Int $x where { @log.push('n2'); False }) { @log.push('nb2'); 'n2' }
    multi method n(Int $x where { @log.push('n3'); True })  { @log.push('nb3'); 'n3' }

    multi method w(Int $x where { @log.push("w1:$x"); True })   { @log.push('wb1'); nextwith(9) }
    multi method w(Int $x where { @log.push("w2:$x"); $x > 5 }) { @log.push('wb2'); "w2:$x" }

    multi method cs(Int $x where { @log.push('c1'); True }) { @log.push('cb1'); callsame() ~ '!' }
    multi method cs(Int $x where { @log.push('c2'); True }) { @log.push('cb2'); 'c2' }
}

@log = ();
is C.m(1), 'm1', 'the first candidate that binds runs';
is @log.join(','), 'm1,mb1', 'a candidate the chain never reaches runs no where';

@log = ();
is C.n(1), 'n3', 'nextsame skips a deferred candidate whose where fails';
is @log.join(','), 'n1,nb1,n2,n3,nb3', 'each deferred where runs once, when reached';

@log = ();
is C.w(1), 'w2:9', 'nextwith matches the next candidate against its own arguments';
is @log.join(','), 'w1:1,wb1,w2:9,wb2', 'once';

@log = ();
is C.cs(1), 'c2!', 'callsame reaches the next candidate';
is @log.join(','), 'c1,cb1,c2,cb2', 'and runs its where once';

class P { method p($x) { "P:$x" } }
class Q is P {
    multi method p(Int $x where { @log.push('q'); True }) { @log.push('qb'); callsame() ~ '+' }
}

@log = ();
is Q.p(3), 'P:3+', 'callsame reaches a parent class method';
is @log.join(','), 'q,qb', 'the winner where runs once';
