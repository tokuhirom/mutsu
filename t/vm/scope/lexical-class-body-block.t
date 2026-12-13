use Test;

# ADR-17639 D2: the per-entry part of a routine's `my class` body (its scalar
# `my`s and plain statements) runs as statements of the routine, right after
# the class registers. Each expected value is rakudo 2026.11's.

plan 15;

{
    sub f($x) { my class C { my $y = $x * 10; method m { "$x/$y" } }; C.m }
    is "{f(1)} {f(2)}", '1/10 2/20', 'a body my is per entry';
}

# The capture is written where the declaration runs, then the body runs: a
# call made before the declaration is reached reads the previous entry.
{
    my $K; my $have = False;
    sub g($x) {
        my $r = $have ?? $K.m !! "none";
        my class D { my $y = $x * 10; method m { "$x/$y" } };
        $K = D; $have = True; $r
    }
    is (1..3).map({ g($_) }).join(' '), 'none 1/10 2/20', 'previous entry before the declaration';
}

{
    sub h($x) { my class E { my $y = $x; method m { $y } }; E.new }
    my @o = h(1), h(2);
    is @o.map(*.m).join(' '), '2 2', 'methods read the latest entry';
}

{
    sub r($n) {
        my class F { my $y = $n; method m { $y } };
        my $s = $n > 0 ?? r($n - 1) !! "-";
        F.m ~ "/" ~ $s
    }
    is r(3), '0/0/0/0/-', 'recursion: every frame reads the latest entry';
}

{
    my @seen;
    sub p($x) { my class G { my $c = 0; method inc { $c++ }; @seen.push: "{$?CLASS.^name} $x" }; G.inc; G.inc }
    is p(5) ~ p(6), '11', 'a body counter restarts per entry';
    is @seen.join(','), 'G 5,G 6', 'a body statement runs per entry with $?CLASS';
}

{
    sub f1 { my class C1 { my $y = 1; method m { $y } }; my $y = 5; C1.m ~ $y }
    is f1() ~ f1(), '1515', 'a later routine my of the same name is its own variable';
}

{
    my $out = '';
    sub f2($x) { my class C2 { my $y = $x; $out ~= C2.m; method m { $y } } }
    f2(4);
    is $out, '4', 'a body statement sees the methods and the body lexicals';
}

{
    sub f3($x) { my class C3 { my $y; method m { $y //= $x * 2 } }; C3.m }
    is f3(3) ~ f3(4), '68', 'a body my without an initializer is fresh per entry';
}

{
    sub f4($x) { if $x { my class C4 { my $y = $x; method m { $y } }; return C4.m }; 0 }
    is f4(7) ~ f4(8), '78', 'a class in a nested block of the routine';
}

{
    sub f6($x) { my class C6 { my $y = $x; method m { -> { $y } } }; C6.m }
    my @c = f6(1), f6(2);
    is @c.map({ $_() }).join(' '), '1 2', 'a closure made by a method keeps its entry';
}

{
    sub f8($x) { my class C9 { my $y = $x; has $.z = $y * 2; method m { $!z } }; C9.new.m }
    is f8(1) ~ f8(5), '210', 'an attribute default reads the body lexical';
}

{
    sub f9($x) { my class D1 { my $p = $?PACKAGE.^name; my $c = $?CLASS.^name; method m { "$p $c $x" } }; D1.m }
    is f9(1), 'D1 D1 1', '$?PACKAGE and $?CLASS in a body initializer';
}

{
    sub f11($x) { my class D3 { my $y = $x; method m { $y }; method set($v) { $y = $v } }; D3 }
    my $k = f11(1);
    $k.set(42);
    is $k.m, 42, 'a method writes the body lexical the other methods read';
}

{
    sub f12($x) { my class D4 { my $y = $x; die "boom $y" if $x > 1; method m { $y } }; D4.m }
    is (try f12(2)) // $!.message, 'boom 2', 'a body statement that dies';
}
