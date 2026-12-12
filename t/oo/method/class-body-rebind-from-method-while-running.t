use Test;

# A method that rebinds a class-body lexical (`$b := 7`) while the class body
# is still running is seen by the body's later reads (#21494). Expected
# answers are rakudo 2026.11's.

plan 7;

my @seen;
class A {
    my $b := 42;
    method t { $b := 7 }
    method c { $b }
    A.t;
    @seen.push: A.c, $b;
}
is-deeply @seen, [7, 7], 'a rebind from a method called in the body reaches the body';

class B { my $b := 42; method t { $b := 7 }; method c { $b } }
B.t;
is B.c, 7, 'a rebind after the body ran';

my @c2;
class C2 { my $b = 42; method t { $b := 7 }; method c { $b }; C2.t; @c2.push: C2.c, $b }
is-deeply @c2, [7, 7], 'a rebind of an assigned lexical while the body runs';

my $x := 42;
my $y := $x;
sub r { $x := 7 }
r();
is $x, 7, 'a sub rebinding an outer bound lexical';
is $y, 42, '... leaves a name bound to the old value alone';

my $p = 1;
my $q := $p;
sub s { $q := 5 }
s();
is "$p $q", '1 5', 'rebinding an alias does not write through to its source';

my $d := 3;
my &cl = { $d := 9 };
cl();
is $d, 9, 'a closure rebinding an outer bound lexical';
