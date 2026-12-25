# `[*] |list` / `[+] |list`, and an object matched against a class, in a
# compiled method body (ADR-22989).
#
# Every method runs often enough to be compiled. `use Test` would keep light
# sub calls off the tier, so the assertions print their own TAP.

my $n = 0;
sub check($got, $expected, $name) {
    $n++;
    if $got eqv $expected { say "ok $n - $name" }
    else {
        say "not ok $n - $name";
        say "# got {$got.raku}, expected {$expected.raku}";
    }
}

class Shape { has $.id = 1 }
class Round is Shape { }
class Oval is Round { }
class Picky { method ACCEPTS($x) { $x.id == 3 } }

class A {
    has @.f = 2, 3, 4;
    has $.s;
    method factors { @!f }
    method times { [*] |@!f }
    method plus { [+] |@!f }
    method called { [*] |self.factors }
    method list($l) { [*] |$l }
    method sum($l) { [+] |$l }
    method minus($l) { [-] |$l }
    method running($l) { ([+] |$l).Str ~ ([\+] |$l).join(',') }
    method in-do($a) {
        return do if $!s {
            my $factor = [*] |self.factors;
            $a * $factor
        } else { $a }
    }
    # An op the tier has no form for, inside the block.
    method odd-do($a, $l) {
        return do if $!s {
            my $m = [max] |$l;
            $a * $m
        } else { $a }
    }
    method is-round { $!s ~~ Round }
    method not-round { $!s !~~ Round }
    method guarded { $!s && $!s !~~ Round && $!s.id == 1 }
    method last-round { @!f.tail ~~ Round }
    method picky { $!s ~~ Picky }
}

sub last-of(&f) { my $r; $r = f() for ^400; $r }

my $a = A.new(s => Shape.new);
check last-of({ $a.times }), 24, 'a product of an attribute';
check last-of({ $a.plus }), 9, 'a sum of an attribute';
check last-of({ $a.called }), 24, 'a product of what a call returned';
check last-of({ $a.in-do(2) }), 48, 'inside a do block';
check last-of({ $a.odd-do(2, (3, 9, 4)) }), 18, 'a do block with an op of the frame';

# The same compiled body over other operands.
check $a.list(()), 1, 'no element: the identity of *';
check $a.sum(()), 0, 'no element: the identity of +';
check $a.list((5,)), 5, 'one element';
check $a.list([1.5e0, 2]), 3e0, 'Num and Int';
check $a.list((0.5, 4)), 2.0, 'Rat';
check $a.list(("3", 4)), 12, 'a Str is numified';
check $a.sum(("3",)), 3, 'one Str';
check $a.sum((True, True)), 2, 'Bools';
check $a.list((2 ** 40, 2 ** 40)), 2 ** 80, 'past the word';
check $a.sum(1 .. 4), 10, 'a Range slips its elements';
check $a.list({ a => 2 }.values), 2, 'a Seq';
check $a.sum(7), 7, 'a value that is no list';
check $a.sum([1, [2, 3]]), 3, 'an inner array counts its elements';
check last-of({ $a.minus((9, 2, 3)) }), 4, 'another operator';
check last-of({ $a.running((1, 2, 3)) }), '61,3,6', 'a scan';

my @cells = 1, 2, 3;
check last-of({ $a.sum(@cells) }), 6, 'an array';
@cells[1] = 10;
check $a.sum(@cells), 14, 'after a store into it';

# Objects against classes.
my $r = A.new(s => Round.new);
my $o = A.new(s => Oval.new);
my $u = A.new;
check last-of({ $a.is-round }), False, 'a parent is no Round';
check last-of({ $r.is-round }), True, 'the class itself';
check last-of({ $o.is-round }), True, 'a subclass';
check $u.is-round, False, 'an undefined attribute';
check last-of({ $a.not-round }), True, 'negated';
check last-of({ $o.not-round }), False, 'negated, a subclass';
check last-of({ $a.guarded }), True, 'in an && chain';
check $r.guarded, False, 'in an && chain that fails';
check A.new(s => Round).is-round, True, 'a type object';
check A.new(s => 5).is-round, False, 'an Int';
my @shapes = Shape.new, Oval.new;
my $e = A.new(f => @shapes);
check last-of({ $e.last-round }), True, 'the last element of an attribute';
$e.f.push(Shape.new);
check $e.last-round, False, 'another class at the same place';
$e.f.push(Round);
check $e.last-round, True, 'a type object at the same place';
check last-of({ $a.picky }), False, 'an ACCEPTS of the program, false';
check A.new(s => Shape.new(id => 3)).picky, True, 'an ACCEPTS of the program, true';

{
    my multi sub infix:<*>(Shape $x, Shape $y) { 'shapes' }
    check $a.times, 24, 'a user infix declared elsewhere';
}

say "1..$n";
