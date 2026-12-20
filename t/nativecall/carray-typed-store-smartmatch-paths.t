use Test;
use NativeCall;

# The paths a NativeCall distance module takes on every call: typed element
# stores into a fresh CArray, `~~ CArray[num64]` against arrays and CArrays,
# and repeated `CArray[num64].new`.

plan 18;

sub copy-to(@items, Mu $type) {
    my $array = CArray[$type].new;
    $array[$_] = @items[$_] for ^@items.elems;
    $array;
}

my @a = 0.5e0, 1.5e0, 2.5e0;
for ^3 {
    my $c = copy-to(@a, num64);
    is $c.list, (0.5e0, 1.5e0, 2.5e0), "num64 copy, round $_";
}
my $i = copy-to([1, -2, 3], int32);
is $i.list, (1, -2, 3), 'int32 copy';
my $u = copy-to([1, 255, 256], uint8);
is $u.list, (1, 255, 0), 'uint8 copy wraps at its width';

my $g = CArray[num64].new;
$g[3] = 4e0;
is $g.elems, 4, 'a store past the end grows';
is $g.list, (0e0, 0e0, 0e0, 4e0), 'the gap reads as zero';
$g[0] = 2;
is $g[0], 2e0, 'an Int into num64 is coerced';

ok copy-to(@a, num64) ~~ CArray[num64], 'a CArray[num64] matches its type';
nok @a ~~ CArray[num64], 'an Array is not a CArray[num64]';
nok [1, 2] ~~ CArray[num64], 'an Int Array is not a CArray[num64]';
nok copy-to(@a, num32) ~~ CArray[num64], 'a CArray[num32] is not a CArray[num64]';
ok copy-to(@a, num32) ~~ CArray[num32], 'a CArray[num32] is a CArray[num32]';
ok copy-to(@a, num64) ~~ CArray, 'a CArray[num64] is a CArray';
nok CArray[num64] ~~ CArray[int32], 'the type objects differ';

my @made = (CArray[num64].new xx 5);
is @made.map(*.^name).unique.elems, 1, 'repeated new makes one type';
is @made.map(*.elems).sum, 0, 'each new array is empty';
is CArray[int64].new.^name, 'NativeCall::Types::CArray[int64]', 'another parameterization';
