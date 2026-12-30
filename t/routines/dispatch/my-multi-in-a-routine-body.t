use Test;

# A `my multi` family a routine body declares (#25495). Each routine is called
# more than once: the family is derived by the first call only.

multi outer-family(Rat $x) { "outer rat" }
multi outer-family(Cool $x) { "outer cool" }
proto with-body($) { "<" ~ {*} ~ ">" }
multi with-body(Rat $x) { "rat" }
multi leaf(Int $x) { deeper($x) // "none" }
multi leaf($x) { "any $x" }
sub deeper($x) { nextsame }

sub twice(&code) { (code(), code()) }

{
    sub f($v) { my multi k(Int $q) { "int $q" }; my multi k(Str $q) { "str $q" }; k($v) }
    is f(1), "int 1", 'the Int candidate';
    is f("a"), "str a", 'the Str candidate';
    is f(2), "int 2", 'the Int candidate again';
}

{
    sub f($v) { my multi k($q) { "any" }; my multi k(Int $q) { "int" }; my multi k(UInt $q) { "uint" }; k($v) }
    is (f(-1), f(1), f("a"), f(-2)).join(" "), "int uint any int", 'a subset candidate ranks above its base';
}

{
    sub fact($n) { my multi go(0) { 1 }; my multi go(Int $m) { $m * go($m - 1) }; go($n) }
    is fact(5), 120, 'literal candidates and a call of the family from inside it';
    is fact(0), 1, 'the literal candidate alone';
}

{
    my $ran = 0;
    sub f($v) {
        my multi k(Int $q where { $ran++; $q > 5 }) { "big" }
        my multi k(Int $q) { "small" }
        k($v)
    }
    is (f(9), f(1), f(7)).join(" "), "big small big", 'where decides on every call';
    is $ran, 3, 'and runs once for each';
}

{
    my $ran = 0;
    sub f($v) { my multi k(Int $q where { $ran++; False }) { "never" }; k($v) }
    throws-like { f(1) }, X::Multi::NoMatch, 'a where that refuses';
    is $ran, 1, 'the refusing where runs once';
}

{
    sub f($v) {
        my $seen = 0;
        my multi k(Int $q) { $seen += $q }
        my multi k(Str $q) { $seen ~= $q }
        k($v); k("1"); k($v);
        $seen
    }
    is f(2), 23, 'the candidates share a variable of the call';
    is f(3), 34, 'each call has its own';
}

{
    sub f($n, $by) {
        my multi k(Int $q) { $q <= 0 ?? $by !! f($q - 1, $by + 1) ~ "/$by" }
        k($n)
    }
    is f(2, 1), "3/2/1", 'a recursive routine: each activation has its own variables';
}

{
    sub f(@v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; @v.map({ k($_) }).join }
    is f([1, "a", 2]), "isi", 'called from a block';
    is f(["b", 3]), "si", 'called from a block again';
}

{
    sub f($v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; -> $x { k($v) ~ $x } }
    my &a = f(1);
    my &b = f("x");
    is a(1) ~ b(2) ~ a(3), "i1s2i3", 'called from a closure that outlives the call';
}

{
    sub f($v) {
        my multi k(Int $q) { "i" }
        my multi k(Str $q) { "s" }
        my sub h($x) { "<" ~ k($x) ~ ">" }
        h($v)
    }
    is f(1) ~ f("a") ~ f(2), "<i><s><i>", 'called from a sibling sub';
}

{
    sub f($v) { my $r = k($v); my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; $r }
    is f(1) ~ f("a"), "is", 'called above the declarations';
}

{
    sub f($v is copy) {
        my multi k(Int $q is rw) { $q++ }
        my multi k(Str $q is rw) { $q ~= "!" }
        k($v); k($v);
        $v
    }
    is f(1), 3, 'is rw binds the caller\'s variable';
    is f("a"), "a!!", 'is rw in the other candidate';
}

{
    sub f { my multi k(Int $q, :$x!) { "x$x" }; my multi k(Int $q, :$y!) { "y$y" }; my multi k(Int $q) { "-" }; k(1, :x(2)) ~ k(1, :y(3)) ~ k(1) }
    is f(), "x2y3-", 'named parameters choose';
    is f(), "x2y3-", 'named parameters choose again';
}

{
    sub f(*@a) { my multi k(Int $q) { "1" }; my multi k(Int $q, $r) { "2" }; my multi k(*@l) { "l" ~ @l.elems }; k(|@a) }
    is f(1) ~ f(1, 2) ~ f(1, 2, 3) ~ f(), "12l3l0", 'a slip of arguments';
}

{
    sub f($v) { my multi outer-family(Int $q) { "own int" }; outer-family($v) }
    is f(1), "own int", 'a candidate added to an outer family';
    is f(1.5), "outer rat", 'the outer candidate is still in it';
    is f("a"), "outer cool", 'and so is the other';
    is outer-family(1), "outer cool", 'the outer family is unchanged';
}

{
    sub f($v) { my multi with-body(Int $q) { "own" }; with-body($v) }
    is f(1), "<own>", 'an outer proto with a body runs';
    is f(1.5), "<rat>", 'for an outer candidate too';
}

{
    sub f($v) { my multi k(Int $q) { "i$q" }; my multi k(Str $q) { "s$q" }; k($v) }
    my $j = f(1 | "a");
    ok $j ~~ Junction, 'a Junction argument threads';
    ok $j eq "sa", 'over each eigenstate';
    my $v = 1.5;
    throws-like { f($v) }, X::Multi::NoMatch, message => /'k(Rat' .* 'Int $q' .* 'Str $q'/;
    is f(3), "i3", 'and the family still works after a failed call';
}

{
    sub f($a, $b) { my multi k(Int $q, $r) { 1 }; my multi k($q, Int $r) { 2 }; k($a, $b) }
    throws-like { f(1, 2) }, X::Multi::Ambiguous, 'an ambiguous call';
    is f(1, "a") ~ f("a", 1), "12", 'the same family where it is not';
}

{
    sub one { my multi k(Int $x) { "1" }; k(4) }
    sub two { my multi k(Int $x) { "2" }; one() ~ k(6) ~ one() }
    is two(), "121", 'families of the same name in two routines';
    is one() ~ two(), "1121", 'in the other order';
}

{
    sub f($v) {
        my multi k(Int $q) { "outer i" }
        my multi k(Str $q) { "outer s" }
        my $r = k($v);
        { my multi k($q, $z) { "inner $z" }; $r ~= "," ~ k($v) ~ "," ~ k($v, 1) }
        $r ~ "," ~ k($v)
    }
    is f(1), "outer i,outer i,inner 1,outer i", 'a block adds a candidate';
    is f("a"), "outer s,outer s,inner 1,outer s", 'and keeps the others';
}

{
    sub f($v) { my multi k(Int $q) { return "early" if $q > 5; "late" }; my multi k(Str $q) { "s" }; k($v) }
    is f(9) ~ f(1), "earlylate", 'return leaves the candidate';
}

{
    sub f($v) { my multi k(Int $q --> Str) { $q > 5 ?? "ok" !! $q }; k($v) }
    is f(6), "ok", 'a return type that holds';
    throws-like { f(1) }, X::TypeCheck::Return, 'and one that does not';
}

{
    class Holder {
        has $.n = 3;
        method m($v) { my multi k(Int $q) { $q * $!n }; my multi k(Str $q) { $q x $!n }; k($v) }
    }
    my $h = Holder.new;
    is $h.m(2) ~ $h.m("a") ~ Holder.new(:n(2)).m("b"), "6aaabb", 'declared in a method, reading its attribute';
}

{
    sub f($v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; my &g = &k; g($v) }
    is f(1) ~ f("a"), "is", 'read as a code object';
    sub g($v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; &k.candidates.elems }
    is g(1), 2, 'and asked for its candidates';
}

{
    sub f($v) { my multi k(Int $q) { "i" ~ (callsame() // "") }; my multi k($q) { "any" }; k($v) }
    is f(1) ~ f(2), "ianyiany", 'callsame inside a candidate';
}

is leaf(3), "any 3", 'nextsame in a routine a candidate calls';
{
    sub f($v) { my multi k(Int $x) { deeper($x) // "none" }; my multi k($x) { "any $x" }; k($v) }
    is f(3), "any 3", 'and through a family of a routine';
    is f(4), "any 4", 'and again';
}

{
    sub f($v) { my multi k(Int $q) { "i$q" }; my multi k(Str $q) { "s$q" }; k($v) }
    is (^8).map({ start f($_ %% 2 ?? $_ !! ~$_) }).map(*.result).join(" "), "i0 s1 i2 s3 i4 s5 i6 s7", 'from several threads';
    sub g($v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; await start { k($v) } }
    is g(1) ~ g("a"), "is", 'called on another thread';
}

{
    sub f($v) { my multi k(Int $q) { "i" }; my multi k(Str $q) { "s" }; use MONKEY; EVAL 'k($v)' }
    is f(1) ~ f("a"), "is", 'called from an EVAL';
}

{
    sub f($v) { my multi k(Int $q, $r = $q + 1) { "$q-$r" }; my multi k(Str $q, $r?) { $r // "no" }; k($v) ~ k($v, 9) }
    is f(1) ~ " " ~ f("a"), "1-21-9 no9", 'optional and defaulted parameters';
}

{
    sub f($v) { my multi k(Int @q) { "ints" }; my multi k(@q) { "list" }; my multi k(%q) { "hash" }; k($v) }
    is f(Array[Int].new(1)) ~ f([1, "a"]) ~ f({a => 1}), "intslisthash", 'containers as arguments';
}

{
    sub f($v) { my multi k(Int:D $q) { "D" }; my multi k(Int:U $q) { "U" }; k($v) }
    is f(1) ~ f(Int) ~ f(2), "DUD", 'definedness decides';
}

{
    sub f($v) { my multi k(Int $q) { 1 }; my multi k(Str $q) { my multi k(Int $z, $y) { 5 }; k(3, 1) }; k($v) }
    is f(1) ~ f("a") ~ f(1), "151", 'a candidate that declares a family of the name';
}

{
    multi late(Str $q) { "early" }
    sub f($v) { my multi late(Int $q) { "own" }; late($v) }
    multi late(Rat $q) { "late" }
    is f("a") ~ f(1), "earlyown", 'an outer candidate declared above';
}

{
    sub f($v) { my multi k(Str $q where /b(.)/) { $0 // "?" }; my multi k(Str $q) { "no" }; k($v) }
    is f("abc") ~ f("a") ~ f("xbz"), "cnoz", 'a regex where sets $/ for the candidate';
}

{
    sub f($v) { my multi k(Int $q, :$n where * > 2) { "big$n" }; my multi k(Int $q, :$n) { "n" ~ ($n // "") }; k($v, :n(1)) ~ k($v, :n(5)) }
    is f(1), "n1big5", 'where on a named parameter';
}

{
    my @log;
    sub f($v) { my multi k(Int $q) { LEAVE @log.push("leave$q"); $q }; my multi k(Str $q) { die "dead $q" }; k($v) }
    is f(1), 1, 'a candidate with LEAVE';
    throws-like { f("x") }, X::AdHoc, message => "dead x", 'an exception leaves the candidate';
    is @log.join, "leave1", 'LEAVE ran';
}

{
    sub f(@n) { my $t = 0; my multi add(Int $q) { $t += $q }; my multi add(Str $q) { $t += $q.chars }; for @n { add($_) }; $t }
    is f([1, "abc", 5]) ~ f([1, 1]), "92", 'called in a for loop';
}

{
    my role R[::T] {
        method m($v) { my multi k(T $q) { "T" }; my multi k(Any $q) { "any" }; k($v) }
    }
    my class A does R[Int] { }
    my class B does R[Str] { }
    is (A.new.m(1), A.new.m("a"), B.new.m(1), B.new.m("a"), A.new.m(1)).join(" "),
        "T any any T T", 'a candidate typed by a role parameter';
    sub f(::T $x, $v) { my multi k(T $q) { "T" }; my multi k(Any $q) { "any" }; k($v) }
    is (f(1, 2), f("a", 2), f("a", "b"), f(1, "b")).join(" "), "T any T any",
        'a candidate typed by a type capture';
}

{
    my $types = 'sub f($v) { my multi k(C $q) { "C" }; my multi k(Any $q) { "any" }; k($v) }; f(C.new) ~ f(1)';
    my @got;
    { my class C { }; @got.push(EVAL $types) }
    { my class C is Int { }; @got.push(EVAL $types) }
    is @got.join(" "), "Cany Cany", 'one EVAL text where a type name means two classes';
    my $extends = 'sub f($v) { my multi e(Int $q) { "own" }; e($v) }; f("a") ~ f(1)';
    @got = ();
    { multi e(Str $q) { "outer1" }; @got.push(EVAL $extends) }
    { multi e(Str $q) { "outer2" }; @got.push(EVAL $extends) }
    is @got.join(" "), "outer1own outer2own", 'one EVAL text extending two outer families';
}

{
    sub c($v) { my multi k(Str $q) { "c$v$q" }; sub inner($w) { my multi k(Int $q) { "ci$v$q" }; k($w) }; inner(1) ~ inner("a") }
    sub d($v) { my multi k(Str $q) { "d$v$q" }; sub inner($w) { my multi k(Int $q) { "di$v$q" }; k($w) }; inner(1) ~ inner("a") }
    is (c(1), d(2), c(3), d(4)).join(" "), "ci11c1a di21d2a ci31c3a di41d4a",
        'an inner routine extends the family of the routine around it';
}

done-testing;
