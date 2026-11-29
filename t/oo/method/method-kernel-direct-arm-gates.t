use Test;

# ADR-19537 §D2a: a JIT method-site arm runs a leaf kernel on its direct
# path only while the spec gate epoch is the one it read when it was built.
# Each block below sets one of the latches folded into that epoch between
# two runs of the same hot sites, and the
# sites must keep answering what the ordinary call answers. A debug build
# also re-asks every folded latch on each direct call, so a latch that moves
# without recording the change aborts this file.

plan 7;

class Animal {
    has $.name;
    has $.legs;
    method describe() { $.name ~ " has " ~ $.legs ~ " legs" }
}
class Dog is Animal {
    has $.breed;
    method full-info() { self.describe() ~ " (" ~ $.breed ~ ")" }
    method twice($n) { $.legs * 2 + $n }
}

sub hot() {
    my $sum = 0;
    for ^300 {
        my $d = Dog.new(name => "Rex", legs => 4, breed => "Lab");
        $sum += $d.full-info.chars + $d.describe.chars + $d.twice(1);
    }
    $sum
}

my $expected = 300 * (20 + 14 + 9);
hot() for ^5;
is hot(), $expected, 'the hot sites';

{
    sub plain($x) { $x + 1 }
    my $h = &plain.wrap(-> $x { callsame() + 1 });
    is hot(), $expected, 'after a routine wrap';
    $h.restore;
}

{
    my atomicint $n = 0;
    $n⚛++;
    is hot(), $expected, 'after an atomic variable';
}

{
    sub infix:<+++>($a, $b) { $a + $b }
    is hot(), $expected, 'after a user infix operator';
}

{
    my class Odd {
        method ^find_method(Mu \type, $name) { callsame }
    }
    is hot(), $expected, 'after a user ^find_method';
}

{
    use fatal;
    is hot(), $expected, 'under use fatal';
}

{
    my $s = 0;
    my $p = start { for ^50 { $s++ } };
    await $p;
    is hot(), $expected, 'after a thread';
}
