use Test;

# ADR-15530: the block literal of `.protect` runs in place, holding the lock.

plan 77;

# Another thread can take the lock: the region gave it back.
sub free($l) { so await Promise.anyof((my $p = start { $l.protect: { 1 } }), Promise.in(20)).then({ $p.status ~~ Kept }) }

for Lock, Lock::Async -> \L {
    my $n = L.^name;
    my $l = L.new;

    is $l.protect({ 42 }), 42, "$n: the value of the block";
    is $l.protect({ my $x = 3; $x + 1 }), 4, "$n: the value of a block with a declaration";
    my $v = 5;
    my $got = $l.protect: { $v };
    $v = 6;
    is $got, 5, "$n: the value is not the variable's container";

    # The value read, sunk or handed back by a plain routine.
    my $y = $l.protect({ 42 });
    is $y, 42, "$n: the value assigned to a variable";
    $y = $l.protect({ my $x = 3; $x + 1 });
    is $y, 4, "$n: and to one that exists";
    sub tail { $l.protect: { $v } }
    is tail(), 6, "$n: the value a routine ends with";

    # Where the block's container is wanted, it is the variable itself.
    $l.protect({ $v })++;
    is $v, 7, "$n: ++ on the result";
    my @e = 1, 2;
    $l.protect({ @e[1] })++;
    is @e[1], 3, "$n: ++ on an element";
    my $b := $l.protect({ $v });
    $b = 8;
    is $v, 8, "$n: a bound result";
    sub raw() is raw { $l.protect: { $v } }
    raw()++;
    is $v, 9, "$n: the result of a raw routine";
    sub ex { return $l.protect({ $v }) }
    is ex(), 9, "$n: an explicit return";
    dies-ok { ex()++ }, "$n: which hands back a copy";
    is $v, 9, "$n: so the variable keeps its value";
    my $w = 1;
    sub late(\x, $) { x }
    is late($l.protect({ $w }), ($w = 2)), 2, "$n: a raw argument sees a later write";
    my $items = [1, 2];
    my @one = $l.protect({ $items });
    is @one.elems, 1, "$n: an itemized array stays one item";

    sub ret { $l.protect: { return 7 }; 8 }
    is ret(), 7, "$n: return leaves the routine";
    ok free($l), "$n: and gives the lock back";

    my @seen;
    for ^5 -> $i { $l.protect: { next if $i == 1; last if $i == 3; @seen.push: $i } }
    is-deeply @seen, [0, 2], "$n: next and last act on the enclosing loop";
    ok free($l), "$n: and give the lock back";

    my $tries = 0;
    for ^1 { $l.protect: { redo if ++$tries < 3 } }
    is $tries, 3, "$n: redo reruns the iteration";
    ok free($l), "$n: and gives the lock back";

    throws-like { $l.protect: { die "oops" } }, X::AdHoc, message => 'oops', "$n: an exception goes through";
    ok free($l), "$n: and gives the lock back";

    my $warned = 0;
    my $after = 0;
    { $l.protect: { warn "w"; $after = 1 }; CONTROL { when CX::Warn { $warned++; .resume } } }
    is-deeply ($warned, $after), (1, 1), "$n: a resumed warning goes on in the block";
    ok free($l), "$n: and the lock is given back";

    my $count = 0;
    await (^4).map: { start { for ^500 { $l.protect: { $count++ } } } };
    is $count, 2000, "$n: no update is lost between threads";

    my %h; my @a;
    await (^4).map: -> $t { start { for ^100 -> $i { $l.protect: { %h{$i}++; @a.push: $i } } } };
    is-deeply (%h.values.sum, @a.elems), (400, 400), "$n: nor of a hash or an array";

    # Waiting inside the block keeps the lock.
    my $gate = Promise.new;
    my $in = Promise.new;
    my $order = '';
    my $first = start { $l.protect: { $in.keep; await $gate; $order ~= 'a' } };
    await $in;
    my $second = start { $l.protect: { $order ~= 'b' } };
    $gate.keep;
    await $first, $second;
    is $order, 'ab', "$n: an await in the block holds the lock";
}

# A re-entrant lock taken twice in place.
{
    my $l = Lock.new;
    my $x = 0;
    $l.protect: { $x++; $l.protect: { $x++ }; $x++ };
    is $x, 3, 'a nested region of the same lock';
    ok free($l), 'both levels are given back';
}

# The block is a block (#23763).
{
    my $l = Lock.new;
    is (gather for ^3 { my $s = $l.protect: { state $n = 0; ++$n }; take $s }).join, '111',
        'state starts over with each evaluation of the block';
    sub nth { $l.protect: { state $n = 0; ++$n } }
    is (nth() for ^3).join, '111', 'also at the end of a routine';
    is (for ^3 { ~$l.protect({ state $n = 0; ++$n }) }).join, '111', 'and inside an expression';
    my @r;
    given 5 { $l.protect: { when 5 { @r.push: 'five' } }; @r.push: 'after' }
    is-deeply @r, ['five', 'after'], 'a matched `when` ends the block, not the enclosing given';
    my $x = 1;
    $l.protect: { my $x = 2; $x++ };
    is $x, 1, "the block's own variable stays in it";
    our $t = 1;
    $l.protect: { temp $t = 2 };
    is $t, 1, 'temp is restored at the end of the block';
    my @p;
    $l.protect: { LEAVE @p.push: 'leave'; KEEP @p.push: 'keep'; ENTER @p.push: 'enter'; @p.push: 'body'; 1 };
    is-deeply @p.sort.list, <body enter keep leave>.list, 'phasers of the block run';
    my $u = 0;
    try $l.protect: { UNDO $u++; die };
    is $u, 1, 'UNDO runs when the block dies';
}

# Receivers that are not a plain lock, or not a plain variable.
{
    class Mine is Lock { method protect(&c) { 'mine ' ~ c() } }
    is Mine.new.protect({ 1 }), 'mine 1', 'a subclass with its own protect';
    class Other { method protect(&c) { 'other ' ~ c() } }
    my $o = Other.new;
    is $o.protect({ 2 }), 'other 2', 'a user class with a method of that name';
    is (Other.new).protect({ 3 }), 'other 3', 'and as a temporary';
    my $made = 0;
    my sub lock { $made++; Lock.new }
    is lock().protect({ 4 }), 4, 'a call as the receiver';
    is $made, 1, 'which is evaluated once';
    class C { has $.l = Lock.new; has $.n = 0; method bump { $!l.protect: { $!n++ }; self.l.protect: { $!n } } }
    my $c = C.new;
    $c.bump for ^50;
    is $c.bump, 51, 'an attribute and an accessor call';
}

# Blocks that need a frame of their own keep the ordinary call.
{
    my $l = Lock.new;
    my $v = 9;
    is $l.protect({ EVAL '$v' }), 9, 'EVAL in the block';
    is $l.protect({ '$v'.EVAL }), 9, '.EVAL in the block';
    dies-ok { Lock.protect({ 1 }) }, 'a type object is refused';
}

# Last, because it changes `protect` for the whole program.
{
    my $l = Lock.new;
    is $l.protect({ 1 }), 1, 'before the wrap';
    Lock.^find_method('protect').wrap(-> |c { 'wrapped ' ~ callsame });
    is $l.protect({ 2 }), 'wrapped 2', 'a wrapped protect takes the call';
}
