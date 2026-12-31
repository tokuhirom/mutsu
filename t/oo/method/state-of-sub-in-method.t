use Test;

# The `state` of a sub declared in a method starts anew with each call of the
# method, whatever way the sub is called.
plan 14;

class Plain { method m { sub f($x) { state $n = 0; $n++; "B$n" }; [f(1), f(1)].join(' ') } }
is Plain.m, 'B1 B2', 'first call of the method';
is Plain.m, 'B1 B2', 'second call of the method';

class Value { method m { sub f($x) { state $n = 0; $n++; "C$n" }; my $z = &f; "{f(1)} {$z(1)}" } }
is Value.m, 'C1 C2', 'the sub and a variable holding it count together';
is Value.m, 'C1 C2', '... in the second call too';

class Optional { method m { sub f($x = 0) { state $n = 0; $n++; "A$n" }; "{f()} {f(1)}" } }
is (Optional.m, Optional.m), ('A1 A2', 'A1 A2'), 'a sub with a default';

class Lexical { method m { my sub f($x) { state $n = 0; $n++; "D$n" }; "{f(1)} {f(1)}" } }
is (Lexical.m, Lexical.m), ('D1 D2', 'D1 D2'), 'a `my sub`';

class Captures { method m($y) { sub f($x) { state $n = 0; $n++; "E$n$y" }; "{f(1)} {f(1)}" } }
is (Captures.m(1), Captures.m(2)), ('E11 E21', 'E12 E22'), 'a sub that reads the method\'s parameter';

class Once {
    method m { my $c = 0; sub g($x) { once $c++; $c }; g(1); g(1) }
}
is (Once.m, Once.m), (1, 1), '`once` runs once for each call of the method';

my @seen;
class Build { submethod BUILD { sub f($x) { state $n = 0; $n++; "I$n" }; @seen.push: "{f(1)} {f(1)}" } }
Build.new; Build.new;
is @seen, ('I1 I2', 'I1 I2'), 'in a submethod BUILD';

class Loop { method m { join '|', do for ^2 { sub f($x) { state $n = 0; $n++; "J$n" }; "{f(1)} {f(1)}" } } }
is (Loop.m, Loop.m), ('J1 J2|J1 J2', 'J1 J2|J1 J2'), 'in a loop body of a method';

class Same {
    sub f($x) { state $n = 0; $n++; "T$n" }
    method outer { f(1) }
    method inner { sub f($x) { state $n = 0; $n++; "B$n" }; "{f(1)} {f(1)}" }
}
is (Same.outer, Same.inner, Same.outer, Same.inner), ('T1', 'B1 B2', 'T2', 'B1 B2'),
    'a sub of the class with the same name keeps its own count';

class Recursive {
    method m($d) { sub f($x) { state $n = 0; ++$n }; f(1); my $inner = $d ?? self.m($d - 1) !! ''; "{f(1)}$inner" }
}
is Recursive.m(2), '222', 'each activation of a recursive method counts for itself';

class Parent { method m { sub f($x) { state $n = 0; ++$n }; f(1); f(1) } }
class Child is Parent { }
is (Child.m, Parent.m, Child.m), (2, 2, 2), 'an inherited method';

role Counting { method m { sub f($x) { state $n = 0; ++$n }; f(1); f(1) } }
class Composed does Counting { }
is (Composed.m, Composed.m), (2, 2), 'a method of a role';
