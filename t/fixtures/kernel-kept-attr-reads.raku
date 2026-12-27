# Loops that read attributes of an object they never change, which a loop
# kernel keeps in a register between polls. Run by
# t/vm/codegen/loop-kernel-keeps-attr-reads.t with kernels on and off and with
# the JIT off; each line is `name=answer`.
class P {
    has $.x is rw;
    has $.y is rw;
    method dist($o) { (($!x - $o.x) ** 2 + ($!y - $o.y) ** 2).sqrt }
    method bind-x(\c) { $!x := c }
}

sub both($p) {
    my $sum = 0e0;
    for ^5000 { my $q = P.new(x => $_, y => $_ * 2); $sum += $p.dist($q) }
    $sum.Int
}
my $p = P.new(x => 0, y => 0);
say "zero={both($p)}";
# A new run reads the attributes again.
$p.x = 3; $p.y = 4;
say "moved={both($p)}";

# Two carried objects, and the same attribute read twice.
{
    my ($a, $b) = P.new(x => 2, y => 3), P.new(x => 5, y => 7);
    my $sum = 0;
    for ^5000 -> $i { $sum += $a.x * $i + $b.x + $a.x + $b.y }
    say "two=$sum";
}
{
    my $a = P.new(x => 1.5e0, y => 2);
    my $sum = 0e0;
    for ^5000 -> $i { $sum += $a.x * $i + $a.y }
    say "num=$sum";
}

# Read only under a condition: unknown on the paths that skip it.
{
    my $a = P.new(x => 9, y => 4);
    my $sum = 0;
    for ^5000 -> $i { if $i % 7 == 3 { $sum += $a.x } else { $sum -= 1 }; $sum += $a.y if $i > 4990 }
    say "cond=$sum";
}

# The overflow bails after the value was kept.
{
    my $a = P.new(x => 9223372036854770000, y => 1);
    my $last = 0;
    for ^9000 -> $i { $last = $a.x + $i }
    say "overflow=$last";
}

# The loop stores into the element the attribute is bound to.
{
    my @e = 1, 2, 3;
    my $a = P.new(x => 0, y => 1);
    $a.bind-x(@e[1]);
    my $sum = 0;
    for ^5000 -> $i { @e[1] = $i; $sum += $a.x }
    say "element=$sum";
}

# The loop stores into the attribute itself.
{
    my $a = P.new(x => 0, y => 1);
    my $sum = 0;
    for ^5000 -> $i { $a.x = $i; $sum += $a.x }
    say "store=$sum";
}

# Another thread ends the loop.
{
    my $a = P.new(x => 0, y => 1);
    my $n = 0;
    my $t = start { sleep 0.2; $a.x = 1 };
    while $a.x == 0 { $n++ }
    await $t;
    say "thread={$n > 0}";
}
