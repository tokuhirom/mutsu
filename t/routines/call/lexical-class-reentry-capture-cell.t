use Test;

# ADR-17639 D1: a `my class` kept across entries of its routine reads the
# most recent entry's frame through one capture cell per method, instead of
# having every method rewritten (and every method cache flushed) per entry.
# Each expected value is rakudo 2026.11's.

plan 12;

# The basic shape: one type, methods read the latest entry.
{
    sub g($x) { my class D { method m { $x } }; D }
    my $a = g(1);
    my $b = g(2);
    is "{$a.m} {$b.m}", "2 2", 'methods read the latest entry';
    ok $a === $b, 'one type object per declaration';
}

# A call made before the declaration is reached reads the previous entry.
{
    my $K; my $have = False;
    sub f($x) {
        my $r = $have ?? $K.m !! "none";
        my class C { my $y = $x * 10; method m { "$x/$y" } };
        $K = C; $have = True; $r
    }
    is (1..3).map({ f($_) }).join(" "), "none 1/10 2/20",
        'body shape: pre-declaration call sees the previous entry';
    my $S; my $h2 = False;
    sub s($x) {
        my $r = $h2 ?? $S.m !! "none";
        my class D2 { method m { $x } };
        $S = D2; $h2 = True; $r
    }
    is (1..3).map({ s($_) }).join(" "), "none 1 2",
        'static shape: pre-declaration call sees the previous entry';
}

# Recursion: outer entries see the innermost entry's statics.
{
    sub r($n) {
        my class C { my $y = $n; method m { $y } };
        my $inner = $n > 0 ?? r($n - 1) !! "-";
        "{C.m}/$inner"
    }
    is r(2), "0/0/0/-", 'recursion reads the innermost entry';
}

# Attribute defaults that read no frame lexical, next to a method that does.
{
    sub ad($x) { my class A { has $.k = 10; method m { $!k * $x } }; A.new.m }
    is "{ad(1)} {ad(2)}", "10 20", 'attribute default with a capturing method';
}

# A `where` constraint on a method parameter that reads the frame.
{
    sub w($lim) {
        my class W { method chk($v where * < $lim) { "ok" } };
        W.chk(1) ~ " " ~ (try { W.chk(5) } // "bad")
    }
    is w(3), "ok bad", 'where constraint reads the current entry';
}

# Private and multi methods share the cell mechanism.
{
    sub pm($x) {
        my class P {
            method !p { $x }
            multi method mm(Int) { "i$x" }
            multi method mm(Str) { "s$x" }
            method all { self!p ~ self.mm(1) ~ self.mm("a") }
        };
        P.all
    }
    is "{pm(1)} {pm(2)}", "1i1s1 2i2s2", 'private and multi methods';
}

# A body `my sub` called from a method.
{
    sub bs($x) { my class B { my sub helper { $x * 100 }; method m { helper() } }; B.m }
    is "{bs(1)} {bs(2)}", "100 200", 'body my sub';
}

# TWEAK closes over the frame like any method.
{
    sub tw($x) { my class T { has $.t; submethod TWEAK { $!t = "tw$x" } }; T.new.t }
    is "{tw(1)} {tw(2)}", "tw1 tw2", 'TWEAK reads the current entry';
}

# An object kept from an earlier entry reads the latest entry too.
{
    sub ko($x) { my class O { method m { $x } }; O.new }
    my $o1 = ko(1);
    my $o2 = ko(2);
    is-deeply ($o1.m, $o2.m), (2, 2), 'kept object reads the latest entry';
}

# An attribute holding a closure created per object.
{
    sub ac($x) { my class AC { has &.cb; method run { &!cb() } }; AC.new(cb => { $x }).run }
    is "{ac(1)} {ac(2)}", "1 2", 'attribute closure';
}
