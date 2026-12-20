use Test;
use NativeCall;

plan 7;

# `C[T]` with type-object operands, evaluated again and again: one type, the
# one the class's `^parameterize` built the first time.
my $first = CArray[num64];
my @seen = (^5).map({ CArray[num64] });
ok (@seen.all === $first), 'CArray[num64] is the same type each time';
is CArray[num64].^name, 'NativeCall::Types::CArray[num64]', 'its name';

my @alt = (^4).map({ $_ %% 2 ?? CArray[num64] !! CArray[int32] });
is @alt.map(*.^name).join(','),
    'NativeCall::Types::CArray[num64],NativeCall::Types::CArray[int32],' ~
    'NativeCall::Types::CArray[num64],NativeCall::Types::CArray[int32]',
    'alternating parameterizations';

my $c = CArray[num64].new;
$c[1] = 2e0;
is $c.elems, 2, 'a new instance of the remembered type';
ok $c ~~ CArray[num64], 'it matches the term';

# A user `^parameterize`: one type per type argument.
class P { method ^parameterize(Mu \c, Mu \t) { c.^mixin(role { }) } }
my @p = (^3).map({ P[Int] });
ok (@p.all === @p[0]), 'P[Int] is one type';
my @q = (^4).map({ $_ %% 2 ?? P[Int] !! P[Str] });
ok (@q[0] === @q[2] && @q[1] === @q[3]), 'alternating arguments keep their types';
