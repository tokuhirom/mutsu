use Test;

plan 12;

# Routines with the same text on one line each see their own block's lexicals.
is EVAL(q[my @r; { my sub h { 5 }; multi g(Int $x) { h() }; @r.push(g(1)) }; { my sub h { 6 }; multi g(Int $x) { h() }; @r.push(g(1)) }; @r]), (5, 6),
    'two multis with one text on one line';
is EVAL(q[my @r; { my sub h { 5 }; sub g(Int $x) { h() }; @r.push(g(1)) }; { my sub h { 6 }; sub g(Int $x) { h() }; my &k = &g; @r.push(k(1)) }; @r]), (5, 6),
    'two subs with one text on one line';

{ my sub h { 5 }; multi g(Int $x) { h() }; is g(1), 5, 'first twin' }; { my sub h { 6 }; multi g(Int $x) { h() }; is g(1), 6, 'second twin' }

# A trait handler in a block calls a sub of that block.
{ sub h { 1 }; multi trait_mod:<is>(Routine $r, :$foo!) { h() }; sub a is foo { 7 }; is a(), 7, 'handler reaches a block sub' }

# The handler runs once per traited routine.
my @log;
{ multi trait_mod:<is>(Routine $r, :$bar!) { @log.push($r.name); is @log.elems, 1, 'handler ran once' }; sub late is bar { 5 }; is late(), 5, 'traited sub works' }

lives-ok { EVAL 'subset G of Int where BEGIN { 3 }; 3 ~~ G' }, 'BEGIN in a subset predicate';

# So do routines with one text in two EVALs.
is EVAL('sub o { sub h { 1 }; sub g { h() }; g() }; o()'), 1, 'first EVAL';
is EVAL('sub o { sub h { 2 }; sub g { h() }; g() }; o()'), 2, 'second EVAL with the same text for g';
is EVAL('sub p { sub h { 3 }; sub g { h() }; my $x = BEGIN g(); $x }; p()'), 3, 'and at BEGIN time';
is EVAL('my $l; sub w { sub wp { "p" }; BEGIN { &wp.wrap(-> { "w" ~ callsame }); $l = "l" }; wp() }; $l ~ w()'), 'lwp',
    'a wrap at BEGIN time in an EVAL stays on the routine';
