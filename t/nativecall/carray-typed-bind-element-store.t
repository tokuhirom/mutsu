use Test;
use NativeCall;

# An element store into a typed `:=`-bound CArray inside a routine reaches the
# instance's ASSIGN-POS, and the variable keeps the instance (#20426;
# Numeric::Pack's `my CArray[uint8] $bytes := nativecast(...)`).

plan 6;

sub stored { my CArray[uint8] $a := CArray[uint8].new(5); $a[0] = 6; $a[0] }
is stored(), 6, 'the element store lands';

sub kept { my CArray[uint8] $a := CArray[uint8].new(5); $a[0] = 6; $a.defined }
ok kept(), 'the variable still holds the instance';

sub several {
    my CArray[uint8] $a := CArray[uint8].new(0, 0, 0);
    $a[$_] = $_ + 1 for ^3;
    $a.list.join(',')
}
is several(), '1,2,3', 'repeated stores in a loop';

sub untyped { my $a := CArray[uint8].new(5); $a[0] = 7; $a[0] }
is untyped(), 7, 'an untyped bind as before';

sub assigned { my CArray[uint8] $a = CArray[uint8].new(5); $a[0] = 8; $a[0] }
is assigned(), 8, 'a typed assignment as before';

my CArray[uint8] $m := CArray[uint8].new(5);
$m[0] = 9;
is $m[0], 9, 'the mainline as before';
