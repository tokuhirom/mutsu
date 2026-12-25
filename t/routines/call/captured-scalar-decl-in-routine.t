use Test;

# `my $x = <value>` in a routine whose `$x` a closure or a nested sub shares
# (#17497). The declaration has a short lane of its own; every shape here has to
# answer the same with and without it.

plan 34;

# -- a fresh variable per call and per iteration ---------------------------
{
    sub counter($start) { my $n = $start; -> { ++$n } }
    my &a = counter(1);
    my &b = counter(10);
    is (a(), a(), b(), a(), b()), (2, 3, 11, 4, 12), 'each call has its own variable';
}
{
    sub each-one() { my @c; for 1..3 { my $v = $_ * 10; @c.push({ $v }) }; @c }
    is each-one().map({ .() }).List, (10, 20, 30), 'each iteration of a loop too';
}
{
    sub rec($n) { my $k = $n; my &c = { $k }; $n == 0 ?? (c(),) !! (c(), |rec($n - 1), c()) }
    is rec(2), (2, 1, 0, 1, 2), 'and each level of a recursion';
}

# -- one container for the routine and its closures --------------------------
{
    sub both() { my $k = 1; my &set = { $k = $_ }; set(5); my $seen = $k; $k = 7; (&set, $seen, $k) }
    is both()[1], 5, 'the routine sees the closure write';
    is both()[2], 7, 'and its own';
}
{
    sub shared() { my $k = 1; my &g = { $k }; $k = 2; g() }
    is shared(), 2, 'the closure sees a later write of the routine';
}
{
    sub nested() { my $acc = 0; sub add($x) { $acc += $x }; add(1); add(2); $acc }
    is nested(), 3, 'a nested sub accumulates into it';
    is nested(), 3, 'and starts again in the next call';
}
{
    sub two() { my $k = 1; my &i = { $k++ }; my &r = { $k }; i(); i(); r() }
    is two(), 3, 'two closures share it';
}

# -- what is stored ------------------------------------------------------------
{
    sub arr() { my $l = [1, 2, 3]; my &c = { $l }; my $n = 0; $n++ for $l; (c().elems, $n) }
    is arr(), (3, 1), 'an Array stays one item';
    sub lst() { my $l = (1, 2, 3); my &c = { $l }; my $n = 0; $n++ for $l; (c().elems, $n) }
    is lst(), (3, 1), 'and so does a List';
    sub hsh() { my $h = { a => 1 }; my &c = { $h<a> }; $h<a> = 2; c() }
    is hsh(), 2, 'a Hash is the same object in both';
}
{
    sub from-var() { my @a = 1, 2; my $r = @a; my &c = { $r }; @a.push(3); c().elems }
    is from-var(), 3, 'an array read from a variable is the same array';
    sub from-scalar() { my $o = 1; my $c = $o; my &g = { $c }; $o = 2; g() }
    is from-scalar(), 1, 'a scalar read from a variable is a copy';
}
{
    sub nil() { my $n = Nil; my &c = { $n }; c() }
    is-deeply nil(), Any, 'Nil gives Any';
    sub typ() { my $n = Int; my &c = { $n }; c() }
    is-deeply typ(), Int, 'a type object is kept';
    sub cod() { my $n = -> { 42 }; my &c = { $n() }; c() }
    is cod(), 42, 'a code value is kept';
    sub sq() { my $s = (1, 2, 3).map(* + 1); my &c = { $s.List }; c() }
    is sq(), (2, 3, 4), 'a Seq is kept';
    sub cont($p is rw) { my $v = $p; my &c = { $v }; $p = 9; c() }
    my $x = 1;
    is cont($x), 1, 'the value of an rw parameter is copied';
}

# -- names and marks ---------------------------------------------------------
{
    sub var-name() { my $kk = 1; my &c = { $kk }; c(); $kk.VAR.name }
    is var-name(), '$kk', 'the container knows its name';
    sub in-closure() { my $kk = 1; my &c = { $kk.VAR.name }; c() }
    is in-closure(), '$kk', 'inside the closure too';
}
{
    my $k = 'outer';
    sub shadow() { my $k = 'inner'; my &c = { $k }; c() }
    is shadow(), 'inner', 'it shadows an outer variable of the name';
    is $k, 'outer', 'which keeps its value';
}
{
    sub param-too($k) { my &c = { my $j = $k; my &d = { $j }; d() }; c() }
    is param-too(3), 3, 'a declaration inside a closure';
}
{
    sub blocks() { my @r; { my $k = 1; @r.push: { $k } }; { my $k = 2; @r.push: { $k } }; @r.map({ .() }).List }
    is blocks(), (1, 2), 'two variables of one name in two blocks';
}
{
    sub ro($k) { $k }
    sub after-ro() { ro(1); my $k = 2; my &c = { $k = 3 }; c(); $k }
    is after-ro(), 3, 'writable after a call with a read-only parameter of the name';
}
{
    sub typed() { my Int $k = 1; my &c = { $k = 'x' }; try c(); $!.defined }
    ok typed(), 'a typed one refuses another type';
    sub dflt() { my $k is default(5) = 1; my &c = { $k = Nil }; c(); $k }
    is dflt(), 5, 'an `is default` one resets to it';
    sub plain-after() { dflt(); my $k = 1; my &c = { $k = Nil }; c(); $k }
    is-deeply plain-after(), Any, 'and an untyped one resets to Any';
}
{
    sub cond($f) { my $k = 1 if $f; my &c = { $k }; c() }
    is cond(True), 1, 'declared under a condition that holds';
    is-deeply cond(False), Any, 'and under one that does not';
    is cond(True), 1, 'and again';
}
{
    sub ev() { my $k = 4; my &c = { $k }; EVAL('$k + 1') + c() }
    use MONKEY-SEE-NO-EVAL;
    is ev(), 9, 'EVAL sees it';
    sub thr() { my $k = 0; my $p = start { $k = 6 }; await $p; $k }
    is thr(), 6, 'a thread writes it';
}
