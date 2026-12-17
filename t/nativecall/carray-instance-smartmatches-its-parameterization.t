use Test;
use NativeCall;

# `$c ~~ CArray[num64]` for an instance of that very parameterization answers
# from the class the type object creates its instances as (#21074). The
# other parameterizations, the bare base and other types keep their answers.

plan 11;

my $n = CArray[num64].new;
$n[0] = 1e0;
ok $n ~~ CArray[num64], 'a CArray[num64] instance matches CArray[num64]';
nok $n ~~ CArray[num32], '... but not CArray[num32]';
nok $n ~~ CArray[int64], '... nor CArray[int64]';
ok $n ~~ CArray, '... and matches the bare CArray';
ok $n ~~ Positional, '... and Positional';

my $i = CArray[int32].new(1, 2);
ok $i ~~ CArray[int32], 'a CArray[int32] instance matches CArray[int32]';
nok $i ~~ CArray[num64], '... but not CArray[num64]';

nok [1e0, 2e0] ~~ CArray[num64], 'a plain Array does not match CArray[num64]';

role Tagged[::T] { }
class Box { }
my \BoxInt = Box.^mixin(Tagged[Int]);
my \BoxStr = Box.^mixin(Tagged[Str]);
my $bi = BoxInt.new;
ok $bi ~~ BoxInt, 'an instance of a mixin type object matches it';
nok $bi ~~ BoxStr, '... and not the same base with other role arguments';
nok Box.new ~~ BoxInt, 'an instance of the bare base does not match the mixin type';
