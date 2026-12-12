use Test;
use NativeCall;

# A subscript store into a typed CArray runs the winning `ASSIGN-POS`
# candidate of the composed class for the index's and the value's types;
# the winner is memoized per type key, so every form must still reach its
# own candidate.

plan 9;

my $s = CArray[Str].new;
$s[0] = 'a';
my int $i = 1;
$s[$i] = 'b';
$s['2'] = 'c';
$s[3] = Str;
is $s[0], 'a', 'Str element stored at an Int index';
is $s[1], 'b', 'Str element stored at a native int index';
is $s[2], 'c', 'Str element stored at a Str index';
nok $s[3].defined, 'a Str type object stores a null element';
is $s.elems, 4, 'four elements';

my $n = CArray[int32].new;
$n[$_] = $_ * 2 for ^5;
$n[5] = '7';
is $n[4], 8, 'int32 element stored from an Int';
is $n[5], 7, 'int32 element stored from a Str value';

my $f = CArray[num64].new;
$f[0] = 1.5e0;
$f[1] = 2;
is $f[0], 1.5e0, 'num64 element stored from a Num';
is $f[1], 2e0, 'num64 element stored from an Int value';
