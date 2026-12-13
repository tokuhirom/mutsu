use Test;

# Interpolating a Seq whose source has not been pulled yet renders its
# elements, as `~` and `.Str` do, and leaves it readable (#21576).

plan 6;

class Counter does Iterator {
    has $.pulled is rw = 0;
    method pull-one { ++$!pulled > 3 ?? IterationEnd !! $!pulled }
}

my $s = Seq.new(Counter.new);
is "[$s]", '[1 2 3]', 'a $-held Seq.new($iterator)';
is "[$s]", '[1 2 3]', 'twice: the interpolation does not consume it';
is $s.List, (1, 2, 3), 'and it can still be listed';

my $b := Seq.new(Counter.new);
is "a{$b}b", 'a1 2 3b', 'a bound Seq in a block part';

is "<{ Seq.new(Counter.new) }>", '<1 2 3>', 'a fresh Seq in a block part';
is "{ (1..3).map(* + 1) }", '2 3 4', 'a .map Seq still renders';
