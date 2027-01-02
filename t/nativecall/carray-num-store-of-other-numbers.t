use NativeCall;
use Test;

# A store into a CArray of floating-point elements takes `.Num` of the value,
# also in a routine that runs often enough to be compiled.

plan 12;

my @values = 1.5, 2, 3e0, 1/3, 10**20, 1.5.FatRat, (10**30 + 1)/(10**29), -0.25, True, "4.5", <6.5>, 7/0;

sub filled($type, @items) {
    my $array = CArray[$type].new;
    $array[$_] = @items[$_] for ^@items.elems;
    $array
}
sub stored($array, $value) { ($array[0] = $value) }

for num64, num32 -> $type {
    my $first = filled($type, @values).list.raku;
    my $bad = 0;
    for ^600 { $bad++ if filled($type, @values).list.raku ne $first }
    is $bad, 0, "{$type.^name}: every fill answers as the first";
    is $first, $type === num64
        ?? '(1.5e0, 2e0, 3e0, 0.3333333333333333e0, 1e+20, 1.5e0, 10e0, -0.25e0, 1e0, 4.5e0, 6.5e0, Inf)'
        !! '(1.5e0, 2e0, 3e0, 0.3333333432674408e0, 1.0000000200408773e+20, 1.5e0, 10e0, -0.25e0, 1e0, 4.5e0, 6.5e0, Inf)',
        '... which is the .Num of each value';
}

my $one = CArray[num64].new(0e0);
my $wrong = 0;
for ^300 {
    for @values -> $v {
        my $answer = stored($one, $v);
        $wrong++ unless $answer ~~ Num && $answer == $v.Num == $one[0];
    }
}
is $wrong, 0, 'the store answers the Num it stored';

dies-ok { stored($one, "x") }, 'a Str that is no number';
dies-ok { stored($one, 1+2i) }, 'a Complex that is no real';
dies-ok { stored($one, Int) }, 'a type object';
is $one[0], Inf, '... leave the element alone';
is stored($one, 1+0i), 1e0, 'a Complex that is real';

my $ints = CArray[int32].new(0);
lives-ok { stored($ints, 2.75) for ^300 }, 'a Rat into an integer element';
is $ints[0], 2, '... is truncated';
