use Test;

# A method's read of a class-body `my` static is answered from the method
# frame's injected binding, memoized per activation (#18274). Every write,
# rebind and shadowing below must still be seen.

plan 9;

class C {
    my $base = 3;
    my $ro = 10;
    my $cnt = 0;
    method m($x) { $x + $base }
    method set($v) { $base = $v }
    method r() { $ro }
    method rb() { my $t = 42; my $a = $ro; $ro := $t; ($a, $ro) }
    method loop() { my $s = 0; for ^3 { $s += $base }; $s }
    method twice() { my $a = $base; self.set($base + 1); ($a, $base) }
    method inc() { $cnt++; $cnt }
    method cl() { my &f = { $base * 2 }; f() }
}

my $c = C.new;
is $c.m(1), 4, 'a method reads the class-body static';
$c.set(7);
is $c.m(1), 8, 'an assignment from another method is seen';
is-deeply $c.rb, (10, 42), 'a rebind in the same activation is seen';
is $c.r, 42, 'the rebind persists to the next call';
is $c.loop, 21, 'reads in a loop';
is-deeply $c.twice, (7, 8), 'a write by a nested call is seen by the caller';
is $c.inc + $c.inc, 3, 'an increment through the static';

class D is C { my $base = 100; method dm { $base } }
is (D.new.dm, D.new.m(0)).join(','), '100,8', 'a subclass static shadows only in its own methods';

role R { my $rv = 5; method rr { $rv } }
class E does R {}
is E.new.rr + E.new.rr, 10, 'a role-body static read from a composed method';
