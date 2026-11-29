use Test;
use NativeCall;

# `//` tests a Proxy operand through its FETCH (#19611), but returns the left
# side as is, container included, as rakudo does. A FETCH that dies throws
# from the `//`, in the interpreter and in JIT-compiled code alike.

plan 9;

my $store = Str;
sub lv() is rw {
    Proxy.new(
        FETCH => sub ($) { $store },
        STORE => sub ($, $v) { $store = $v },
    )
}

is lv() // 'dflt', 'dflt', '// on a Proxy fetching a type object takes the right side';

my $bound := lv();
is $bound // 'dflt2', 'dflt2', '// on a bound Proxy variable takes the right side';

$store = 7;
is lv() // 'dflt', 7, '// on a Proxy fetching a defined value gives that value';
is (lv() // 5).VAR.^name, 'Proxy', '// returns its left side as is, Proxy included';

my $a = CArray[Str].new('x', 'y', Str);
is $a[2] // 'null', 'null', '// on a NULL CArray[Str] slot takes the right side';
is $a[1] // 'null', 'y', '// on a set CArray[Str] slot gives its string';

sub boom() is rw {
    Proxy.new(FETCH => sub ($) { die 'fetch died' }, STORE => sub ($, $) {})
}
throws-like { my $v = boom() // 1 }, X::AdHoc, message => 'fetch died',
    '// propagates a dying FETCH';

# Enough calls for the JIT to compile the `//` site.
sub pick($i) { my $p := lv(); $p // $i }
$store = Str;
my $sum = 0;
$sum += pick($_) for ^500;
is $sum, 124750, '// on a Proxy stays right once its site is JIT-compiled';

sub pick-boom($i) { my $p := boom(); (try { $p // $i }) // -1 }
my $caught = 0;
$caught += pick-boom($_) for ^500;
is $caught, -500, 'a dying FETCH under a JIT-compiled `//` throws every time';
