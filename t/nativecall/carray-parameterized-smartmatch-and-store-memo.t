use Test;
use NativeCall;

plan 12;

# `$v ~~ CArray[T]` in a routine called many times answers from the type the
# first evaluation built; every call must still give the right answer.
sub is-num64($v) { $v ~~ CArray[num64] }
sub is-int32($v) { $v ~~ CArray[int32] }

my $n = CArray[num64].new;
my $i = CArray[int32].new;
my @answers;
for ^20 {
    @answers.push: is-num64($n), is-num64($i), is-num64([1e0]), is-num64(Any),
                   is-int32($i), is-int32($n);
}
is @answers.elems, 120, 'all matches ran';
ok @answers[0, 6 ... *].all, 'num64 array matches CArray[num64] every time';
ok !@answers[1, 7 ... *].any, 'int32 array never matches CArray[num64]';
ok !@answers[2, 8 ... *].any, 'a Raku Array never matches CArray[num64]';
ok !@answers[3, 9 ... *].any, 'Any never matches CArray[num64]';
ok @answers[4, 10 ... *].all, 'int32 array matches CArray[int32] every time';
ok !@answers[5, 11 ... *].any, 'num64 array never matches CArray[int32]';

# Negated form takes the same route.
sub not-num64($v) { $v !~~ CArray[num64] }
ok (not-num64($i) for ^5).all, '!~~ CArray[num64] on another parameterization';
ok !(not-num64($n) for ^5).any, '!~~ CArray[num64] on its own parameterization';

# Repeated typed stores and reads through the remembered role and
# operator dispatcher.
sub fill($array, @items) { $array[$_] = @items[$_] for ^@items.elems; $array }
my $c = CArray[num64].new;
fill($c, (0.5e0, 1.5e0, 2.5e0)) for ^10;
is-deeply (^3).map({ $c[$_] }).List, (0.5e0, 1.5e0, 2.5e0), 'num64 stores read back';

my $d = CArray[int32].new;
fill($d, (3, -4, 5)) for ^10;
is-deeply (^3).map({ $d[$_] }).List, (3, -4, 5), 'int32 stores read back';

# A plain Raku array inside the same scope still subscripts normally.
my @plain;
fill(@plain, (1, 2, 3)) for ^3;
is-deeply @plain.List, (1, 2, 3), 'plain array stores in the NativeCall scope';
