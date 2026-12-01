# Loop shapes appending non-literal operands to an append-only `Str` slot
# (#19751, on ADR-19681): an Int, `Str` constants around an Int, and another
# `Str` slot's text. Run by t/control/loop-kernel-str-append-operands.t with
# kernels on, off and with the JIT off. Each line is `name=answer`; the three
# transcripts must agree.

# An Int: its decimal text.
sub int-text() { my $s = ''; for ^3000 -> $i { $s ~= $i }; "$s.chars(),{$s.substr(*-8)}" }
int-text() for ^3;
say "int={int-text()}";

# Negative Ints and zero.
sub neg() { my $s = ''; for ^600 -> $i { $s ~= $i - 300 }; "$s.chars(),{$s.substr(0, 12)}" }
neg() for ^3;
say "neg={neg()}";

# `"k$i"` and `"<$i>"`: literals around an Int, appended piece by piece.
sub key() { my $s = ''; for ^2000 -> $i { $s ~= "k$i" }; "$s.chars(),{$s.substr(*-10)}" }
key() for ^3;
say "key={key()}";
sub wrap() { my $s = ''; for ^2000 -> $i { $s ~= "<$i>" }; "$s.chars(),{$s.substr(*-12)}" }
wrap() for ^3;
say "wrap={wrap()}";

# Another `Str` variable's text, and the benchmark's mix of all three.
sub sep() { my $s = ''; my $sep = ', '; for ^2000 -> $i { $s ~= $i; $s ~= $sep }; "$s.chars(),{$s.substr(*-12)}" }
sep() for ^3;
say "sep={sep()}";
sub mixed() {
    my $s = ''; my $sep = ',';
    for ^3000 -> $i { $s ~= $i; $s ~= $sep; $s ~= "<$i>" }
    "$s.chars(),{$s.substr(*-16)}"
}
mixed() for ^3;
say "mixed={mixed()}";

# A source text that composes with the text before it: each such append
# declines in the kernel and is done generically.
sub combining() { my $s = 'e'; my $c = "\x[301]"; for ^40 { $s ~= $c }; "$s.chars(),$s.codes()" }
combining() for ^3;
say "combining={combining()}";

# The source slot is appended to as well: the run's held buffer goes back
# into its slot before the other append reads it.
sub both() { my $a = ''; my $b = 'x'; for ^300 { $a ~= $b; $b ~= 'y' }; "$a.chars(),$b.chars()" }
both() for ^3;
say "both={both()}";

# A bail after the Int append (the `*` overflows at the 63rd iteration): the
# kernel cuts that iteration's appends off, and the generic rerun redoes them.
sub bail() {
    my $s = ''; my $n = 1;
    for ^100 -> $i { $s ~= $i; $s ~= "<$i>"; $n = $n * 2 }
    "$s.chars(),$n"
}
bail() for ^3;
say "bail={bail()}";

# Appending a variable to itself is not a kernel shape.
sub self-append() { my $s = 'ab'; for ^10 { $s ~= $s }; $s.chars }
self-append() for ^3;
say "self={self-append()}";
