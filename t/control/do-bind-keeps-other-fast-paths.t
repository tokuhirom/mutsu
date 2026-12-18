use Test;
use NativeCall;

# A `$!do` rebind (NativeCall binds one per `is native` routine) changes only
# the calls of its own routine. Other routines keep their fast paths, and a
# later `.wrap` of another routine is still honored once they are hot (#22598).

plan 8;

sub labs(long --> long) is native {*}
sub strlen(Str --> size_t) is native {*}

sub add($x, $y) { $x + $y }
sub mul(Int $x, Int $y --> Int) { $x * $y }

my $s = 0;
$s = add($s, 1) for ^2000;
is $s, 2000, 'a hot plain sub runs its own body';

my $p = 1;
$p = mul($p, 1) for ^2000;
is $p, 1, 'a hot typed sub runs its own body';

my $n = 0;
$n += labs(-3) for ^500;
is $n, 1500, 'the native routine runs its bound body in a loop';
is strlen("hello"), 5, 'another native routine';

&add.wrap(-> $x, $y { callsame() + 100 });
is add(1, 2), 103, 'a wrap after the native declarations is honored';
my $w = 0;
$w = add($w, 0) for ^300;
is $w, 30000, 'the wrapped sub keeps its wrapper in a hot loop';

&labs.wrap(-> $x { callsame() * 10 });
is labs(-4), 40, 'a wrap of a native routine runs around its bound body';
is mul(6, 7), 42, 'an unwrapped sub still runs its own body';
