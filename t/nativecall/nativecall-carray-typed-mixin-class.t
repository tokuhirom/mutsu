use Test;
use NativeCall;

plan 9;

# `CArray[Str]` is upstream NativeCall's `CArray.^mixin(TypedCArray[Str])`
# renamed by `^set_name`. `CArray[Str].new` is `nqp::create(self)`, which must
# allocate an instance of that composed class (not compose the role onto every
# new instance), and the instance's type must be the parameterization itself.

my $T = CArray[Str];
my $r = $T.new;
ok $r.WHAT === $T, 'an instance of CArray[Str] has CArray[Str] as its type';
is $r.WHAT.^name, 'NativeCall::Types::CArray[Str]', 'the type keeps its ^set_name name';
ok $r ~~ CArray, 'the instance is a CArray';

$r[0] = "a";
$r[1] = "b";
$r[3] = "d";
is $r[0] ~ $r[1], 'ab', 'stored strings read back';
is $r.elems, 4, 'a store past the end grows the array';
$r[3] = Str;
nok $r[3].defined, 'storing the Str type object stores a null';

my $i = CArray[int32].new;
$i[2] = 5;
is-deeply $i.list, (0, 0, 5), 'a CArray[int32] store zero-fills the gap';

# Two instances do not share storage.
my $a = CArray[Str].new;
my $b = CArray[Str].new;
$a[0] = "x";
is $b.elems, 0, 'a fresh instance has its own storage';

# The parameterization is cached: the same type object every time.
ok CArray[Str] === CArray[Str], 'CArray[Str] names one type object';
