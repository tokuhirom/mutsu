# Loop shapes around an append-only `Str` slot (`$s ~= "lit"`, ADR-19681),
# run by t/control/loop-kernel-str-append.t with kernels on, off and with the
# JIT off. Each line is `name=answer`; the three transcripts must agree.

# The plain accumulation: a kernel carries `$s` as its byte length.
sub plain() { my $s = ''; for ^5000 { $s ~= 'x' }; $s.chars }
plain() for ^3;
say "plain={plain()}";

# `$s = $s ~ "lit"` is the same fused opcode without the `''` seed.
sub reassign() { my $s = 'a'; for 1..3000 { $s = $s ~ 'bc' }; $s.chars }
reassign() for ^3;
say "reassign={reassign()}";

# A bail after the append in the same iteration (the `*` overflows at the
# 63rd iteration): the kernel cuts that iteration's append off again, and the
# generic rerun appends it once.
sub bail() {
    my $s = ''; my $n = 1;
    for ^100 { $s ~= 'ab'; $s ~= 'c'; $n = $n * 2 }
    "$s.chars(),$n"
}
bail() for ^3;
say "bail={bail()}";

# A non-ASCII literal that starts at a boundary appends unchanged.
sub snow() { my $s = 'é'; for ^1000 { $s ~= '☃' }; "$s.chars(),$s.codes(),{$s.substr(0, 3)}" }
snow() for ^3;
say "snow={snow()}";

# Literal widths around the helper's immediate: up to 7 bytes travel packed
# in the call (ASCII and a multi-byte 7-byte literal), 8 and more through the
# constant pool.
sub widths() {
    my $s = '';
    for ^500 { $s ~= 'abcdefg'; $s ~= 'abcdefgh'; $s ~= 'é☃é' }
    "$s.chars(),$s.codes(),{$s.substr(15, 3)}"
}
widths() for ^3;
say "widths={widths()}";

# A combining literal composes across the join: not a kernel shape.
sub combine() { my $s = 'e'; for ^40 { $s ~= "\x[301]" }; "$s.chars(),$s.codes()" }
combine() for ^3;
say "combine={combine()}";

# A second name for the string keeps the old text.
sub alias() { my $s = 'a'; my $b = $s; for ^2000 { $s ~= 'b' }; "$b,$s.chars()" }
alias() for ^3;
say "alias={alias()}";

# An Int, an undefined and a typed slot: not `Str` slots at entry.
sub int-seed() { my $s = 5; for ^2000 { $s ~= 'x' }; "$s.chars(),{$s.substr(0, 2)}" }
int-seed() for ^3;
say "int-seed={int-seed()}";
sub undef-seed() { my $s; for ^2000 { $s ~= 'x' }; $s.chars }
undef-seed() for ^3;
say "undef-seed={undef-seed()}";
sub typed() { my Str $s = ''; for ^2000 { $s ~= 'x' }; $s.chars }
typed() for ^3;
say "typed={typed()}";

# A read of the string inside the loop: not append-only.
sub reads() { my $s = ''; my $t = 0; for ^2000 { $s ~= 'x'; $t = $t + $s.chars }; $t }
reads() for ^3;
say "reads={reads()}";

# Captured by a closure (an env-mirrored slot).
sub captured() { my $s = ''; my &f = { $s.chars }; for ^2000 { $s ~= 'x' }; f() }
captured() for ^3;
say "captured={captured()}";

# Alongside an Int accumulator, and in a nested loop.
sub mixed() {
    my $s = ''; my $sum = 0;
    for ^3000 -> $i { $s ~= 'x'; $sum = $sum + $i }
    "$s.chars(),$sum"
}
mixed() for ^3;
say "mixed={mixed()}";
sub nested() { my $s = ''; for ^60 { for ^50 { $s ~= 'yz' } }; $s.chars }
nested() for ^3;
say "nested={nested()}";

# Two append-only slots in one loop: the run holds one slot's buffer at a
# time (ADR-19681 D6), so alternating appends put one back and take the other.
sub two-slots() {
    my $a = ''; my $b = 'b';
    for ^3000 { $a ~= 'x'; $b ~= 'yz' }
    "$a.chars(),$b.chars(),{$b.substr(0, 3)}"
}
two-slots() for ^3;
say "two-slots={two-slots()}";

# Long enough to cross several back-edge polls, each of which puts the held
# buffer back into its slot before the next append takes it out again.
sub polls() { my $s = 'p'; for ^20000 { $s ~= 'ab' }; "$s.chars(),{$s.substr(39995)}" }
polls() for ^3;
say "polls={polls()}";

# A while loop.
sub while-loop() { my $s = ''; my $i = 0; while $i < 3000 { $s ~= 'w'; $i = $i + 1 }; $s.chars }
while-loop() for ^3;
say "while={while-loop()}";
