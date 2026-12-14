use Test;
use NativeCall;

# A typed CArray store whose value is not already the element's native type
# runs upstream NativeCall's `Any:D` candidate, which coerces the value with a
# method call (`nqp::unbox_n($value.Num)`, `nqp::unbox_i($value.Int)`). Core
# scalar values take the straight-line lane; anything else -- a user class, a
# subclass of a core type -- must still reach its own coercion method.

plan 15;

my $n = CArray[num64].new;
$n[0] = 1.5;
is $n[0], 1.5, 'a Rat stored into CArray[num64]';
$n[1] = 3;
is $n[1], 3, 'an Int stored into CArray[num64]';
$n[2] = "2.25";
is $n[2], 2.25, 'a numeric Str stored into CArray[num64]';
$n[3] = True;
is $n[3], 1, 'a Bool stored into CArray[num64]';

my $i = CArray[int32].new;
$i[0] = 2.75;
is $i[0], 2, 'a Rat stored into CArray[int32] truncates';
$i[1] = "7";
is $i[1], 7, 'a numeric Str stored into CArray[int32]';

class Weight {
    method Num { 4.5e0 }
    method Int { 12 }
}
$n[4] = Weight.new;
is $n[4], 4.5, 'a user class stored into CArray[num64] uses its own .Num';
$i[2] = Weight.new;
is $i[2], 12, 'a user class stored into CArray[int32] uses its own .Int';

class MyRat is Rat {
    method Num { 99e0 }
}
$n[5] = MyRat.new(1, 2);
is $n[5], 99, 'a Rat subclass stored into CArray[num64] uses its own .Num';

# The same store, repeated, keeps answering (the lane's verdict is memoized).
my $r = 7/2;
$n[$_] = $r for ^3;
is-deeply $n[0..2].List, (3.5e0, 3.5e0, 3.5e0), 'a repeated Rat store';
is $r, 3.5, 'the stored Rat variable is unchanged';
my $value = 0.25;
$n[6] = $value;
is $value, 0.25, 'a caller variable named like the parameter is untouched';
$i[$_] = 5.5 for ^3;
is-deeply $i[0..2].List, (5, 5, 5), 'a repeated Rat store into CArray[int32]';

# A value whose coercion fails still dies at the store.
throws-like { $n[7] = "abc" }, Exception,
    message => /'cannot unbox to a native number'/,
    'a non-numeric Str dies at the store';
is $n[0], 3.5, 'a failed store leaves the other elements alone';
