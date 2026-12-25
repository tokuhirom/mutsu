# A compiled method body (ADR-22739) resolves the subs it calls from the
# package of the class that declares the method, whoever calls it.
#
# `use Test` turns the direct sub call of a compiled body off, so this file
# prints its own TAP.

my $n = 0;
my $failed = 0;
sub check($got, $expected, $what) {
    $n++;
    my $ok = $got eqv $expected;
    $failed++ unless $ok;
    say ($ok ?? 'ok' !! 'not ok') ~ " $n - $what";
    say "# got $got.raku(), expected $expected.raku()" unless $ok;
}

module Shapes {
    class A {
        sub tag($x) { "A$x" }
        sub max($x, $y) { "A-max" }
        sub opt($x, :$by = 1) { "A{$x * $by}" }
        method tag-it($x) { tag($x) }
        method top($x, $y) { max($x, $y) }
        method named($x) { opt($x, by => 3) }
        method dies($x) { die "odd" if $x %% 2; tag($x) }
    }
    class B {
        sub tag($x) { "B$x" }
        sub opt($x, :$by = 1) { "B{$x * $by}" }
        method both($x, $o) { tag($x) ~ $o.tag-it($x) ~ tag($x) }
        method top($x, $y, $o) { max($x, $y) ~ $o.top($x, $y) ~ max($x, $y) }
        method named($x, $o) { opt($x, by => 2) ~ $o.named($x) ~ opt($x) }
        method survives($x, $o) {
            my $r = '';
            try { $r = $o.dies($x) }
            $r ~ tag($x)
        }
    }
    class C is A {
        sub tag($x) { "C$x" }
        method own($x) { tag($x) ~ self.tag-it($x) }
    }
    role R {
        sub tag($x) { "R$x" }
        method role-tag($x) { tag($x) }
    }
    class D does R {
        method through($x, $o) { $o.tag-it($x) ~ self.role-tag($x) }
    }
}

my $a = Shapes::A.new;
my $b = Shapes::B.new;
my $c = Shapes::C.new;
my $d = Shapes::D.new;

# Enough calls for every body to be compiled, each shape's answers collected.
sub seen(&call) {
    my %seen;
    %seen{call()}++ for ^1500;
    %seen.keys.sort.join(' ')
}

check seen({ $b.both(1, $a) }), 'B1A1B1', 'a sub of the same name in both classes';
check seen({ $a.tag-it(1) }), 'A1', 'the callee called from the mainline';
check seen({ $b.both(1, $a) }), 'B1A1B1', 'and from the other class again';
check seen({ $b.top(3, 4, $a) }), '4A-max4', 'a sub that hides a built-in in one class only';
check seen({ $b.named(1, $a) }), 'B2A3B1', 'subs with named arguments';
check seen({ $c.own(1) }), 'C1A1', 'an inherited method keeps the subs of its own class';
check seen({ $d.through(1, $a) }), 'A1R1', 'a role method keeps the subs of the role';
check seen({ $b.survives(1, $a) }), 'A1B1', 'a callee that returns';
check seen({ $b.survives(2, $a) }), 'B2', 'a callee that dies leaves the package as it was';

say "1..$n";
exit $failed ?? 1 !! 0;
