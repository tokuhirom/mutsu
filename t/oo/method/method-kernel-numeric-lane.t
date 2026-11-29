use Test;

# ADR-19537 D3: a method kernel with no string op and a numeric last op runs
# on the numeric lane (`vm_method_kernel_num`), which bails at a read that
# yields a Str instead of at the operator that consumes it. Every answer must
# be the ordinary call's, hot (the kernel runs) and with a bail mid-loop.

plan 14;

class P {
    has $.x;
    has $.y;
    has $.s = 'ab';
    method dist(P $o) { (($!x - $o.x) ** 2 + ($!y - $o.y) ** 2).sqrt }
    method root() { ($!x * 1).sqrt }
    method scaled() { $!x * 1.5e0 + $!y }
    method label() { $!s ~ '1' }
    method twice() { self.label * 2 }
    method nested() { self.scaled * 2 }
}

my $o = P.new(x => 0, y => 0);
my $sum = 0e0;
$sum += P.new(x => $_, y => 2 * $_).dist($o) for ^200;
is-approx $sum, 44497.75275224582, 'a hot distance over many receivers';
isa-ok P.new(x => 3, y => 4).dist($o), Num, 'sqrt of an Int sum is a Num';

is P.new(x => 16, y => 0).root, 4e0, 'sqrt of an Int attribute';
ok P.new(x => -4, y => 0).root.isNaN, 'sqrt of a negative Int is NaN';
is P.new(x => 2, y => 1).scaled, 4e0, 'a Num constant mixes into a Num';
is P.new(x => 2, y => 1).nested, 8e0, 'a numeric self-call inside a numeric kernel';

# A Str attribute read by a numeric kernel: the generic path coerces it.
is P.new(x => '9', y => 0).root, 3e0, 'a Str attribute takes the generic path';
is P.new(x => '2', y => '1').scaled, 4e0, 'Str attributes in a mixed sum';

# A self-call whose leaf kernel answers a Str, consumed by `*`.
is P.new(s => '2').twice, 42, 'a Str leaf result consumed numerically';

# Bails mid-loop: Str receivers interleaved with numeric ones, past the
# kernel's bail streak, must keep giving the ordinary answers.
{
    my @r;
    for ^30 -> $i {
        my $p = P.new(x => $i %% 2 ?? $i !! ~$i, y => 1);
        @r.push: $p.scaled;
    }
    is @r.sum, 682.5e0, 'Str and Int receivers interleaved';
    is P.new(x => 4, y => 0).scaled, 6e0, 'the kernel still answers after the bails';
}

# Overflow on the Int path widens on the generic path.
is P.new(x => 2**40, y => 2**40).dist(P.new(x => -2**40, y => 0)),
    2458582741758.582e0, 'an overflowing square takes the generic path';

# A Num base to `** 2` is not a kernel op; the answer is still a Num.
is P.new(x => 1.5e0, y => 0).dist($o), 1.5e0, 'a Num coordinate';
is P.new(x => 3, y => 4).dist(P.new(x => 0.5, y => 0.5)), 4.301162633521313e0,
    'a Rat argument coordinate';
